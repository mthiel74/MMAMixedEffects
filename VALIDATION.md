# Validation record

`MMAMixedEffects` is validated at three independent levels: focused Wolfram
verification tests, fitted-model regressions against fixed external targets,
and live runs of current R and Python implementations. R and Python are
validation dependencies only; no external language is called by a fitting
function.

## Final environment

- Wolfram Language 15.0.1 for Mac OS X ARM (64-bit), 2 July 2026 build.
- R 4.4.1 with lme4 2.0.1, nlme 3.1-164, lmerTest 3.2.1,
  pbkrtest 0.5.5, and glmmTMB 1.1.14.
- Python 3.11.8 with statsmodels 0.14.5, NumPy 2.4.4, pandas 2.3.3,
  and SciPy 1.16.3.

The generated metadata files in `Validation/` record the versions and current
run results.

## Native Wolfram verification

`Tests/RunAllTests.wls` runs every maintained test file in a fresh kernel.
The final result is 295 succeeded and 0 failed:

| Suite | Tests |
|---|---:|
| Gaussian engine | 39 |
| Generalized engine | 26 |
| Advanced response families | 44 |
| Nonlinear engine | 22 |
| Small-sample inference | 32 |
| User-facing Gaussian/generalized interface | 45 |
| Treatment-by-time IID longitudinal regression | 10 |
| Treatment-by-time robustness and inference | 10 |
| User-facing nonlinear interface | 19 |
| Gaussian external-reference regressions | 15 |
| Nonlinear external-reference regressions | 7 |
| Satterthwaite/Kenward-Roger regressions | 8 |
| Additional documentation-reference regressions | 18 |
| **Total** | **295** |

These tests cover likelihood identities and constants, sparse random designs,
crossed and nested grouping factors, covariance boundaries, residual
correlation, heteroscedastic variance functions, weights, offsets, missing-row
auditing, normalized advanced families, zero-inflated and hurdle responses,
Laplace and adaptive quadrature, nonlinear derivatives and modes, fitted-model
properties and predictions, progress reporting and monitor hooks, optimizer
fallback, convergence diagnostics, and small-sample inference.

The treatment-by-time suite uses 24 patients assigned at patient level and observed at six
visits, seeded IID Gaussian observation errors, and a patient random intercept.
It checks the full fitted result and the explicitly defined illustrative
visit-5 contrast against live R and Python reference fits. The adversarial
extension also checks the full fixed-effect covariance, all visit contrasts,
small-sample inference, invariances, sensitivity models, and explicit
missing-row exclusion. See
`Validation/TREATMENT_TIME_INTERACTION.md`.

Run the gate with:

```sh
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script "Tests/RunAllTests.wls"
```

For a faster regression check of the original user-facing Gaussian,
generalized, nonlinear, and inference interfaces, run:

```sh
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script "Tests/RunOriginalFunctionalitySpotChecks.wls"
```

That focused gate contains 96 tests; it complements rather than replaces the
295-test release gate.

## Live Gaussian and nonlinear comparisons

`CompareLiveResults.py` currently reports 18 of 18 passing comparisons. The
models are:

- Sleepstudy correlated intercept/slope under ML and REML;
- Sleepstudy random intercept and independent intercept/slope blocks;
- Orthodont correlated intercept/slope;
- Rail and Dyestuff random-intercept models;
- crossed Penicillin plate/sample effects;
- nested Pastes batch/sample effects;
- Orange logistic growth;
- Loblolly asymptotic growth;
- Soybean logistic growth.

Every Wolfram fit converged. The 12 R comparisons include all Gaussian and
nonlinear models; six independently fitted statsmodels comparisons cover the
supported Gaussian subset. Fixed effects, covariance components, residual
variance, log likelihood, and AIC are compared where the external convention
is identical. The current maximum differences and the predeclared tolerances
are stored row by row in `live-reference-comparison.csv`.

The nonlinear tolerances are scale-aware and fixed before comparison. Orange
uses a 0.006 absolute fixed-parameter tolerance (less than 1e-5 relative at
the midpoint scale); Loblolly and Soybean use 0.001. All nonlinear likelihood
tolerances are 0.0002.

## Live generalized and residual-structure comparisons

`CompareExtendedResults.py` currently reports 6 of 6 passing models:

| Model | External implementation | Main quantities checked |
|---|---|---|
| cbpp binomial, Laplace | lme4 | fixed effects, herd variance, likelihood |
| cbpp binomial, AGHQ9 | lme4 | fixed effects, herd variance |
| Poisson exposure/offset, AGHQ9 | lme4 | fixed effects, group variance |
| Gamma log-link GLMM | glmmTMB | fixed effects, variance, dispersion, likelihood |
| Orthodont compound symmetry | nlme | fixed effects, correlation, likelihood |
| BodyWeight power variance by Time | nlme | six fixed effects, full random covariance regression, residual variance, power, likelihood |

The BodyWeight regression is deliberately stringent because it jointly
identifies an unstructured random intercept/slope covariance and an estimated
heteroscedastic residual scale. The final Wolfram likelihood at the exact nlme
optimum agrees to 6.8e-13; the independently optimized public fit agrees within
9.5e-6 for fixed effects and 9.2e-11 for log likelihood.

lme4's discrete AGHQ reporting convention has a different additive likelihood
constant for `nAGQ>1`; those two rows compare parameters and covariance while
normalized quadrature constants are tested directly in the Wolfram engine.
No incompatible likelihoods are presented as equal.

## Live small-sample inference comparisons

`CompareInferenceResults.py` reports 8 of 8 passing quantities against
lmerTest and pbkrtest on Sleepstudy:

- Satterthwaite denominator degrees of freedom, t statistic, and p value;
- Kenward-Roger numerator and denominator degrees of freedom, F statistic,
  p value, and F scaling.

The largest current degrees-of-freedom difference is 1.64e-5, the largest
statistic difference is 1.40e-5, and p-value differences are approximately
1e-11. The Wolfram implementation uses analytic marginal-covariance
derivatives in natural covariance-element coordinates for applicable Gaussian
REML models.

## Eighteen additional documentation-derived models

`RunRAdditionalReferenceSuite.R`,
`RunWolframAdditionalReferenceSuite.wls`, and
`CompareAdditionalResults.py` add exactly six independently sourced examples
for each public fitting function:

| Fitter | Models | Release gate |
|---|---|---|
| `MixedEffectsModelFit` | Machines, Oats, Pixel, Ovary AR(1), Wafer, Dietox | convergence plus fixed effects, covariance, residual scale, fitted values, and likelihood where conventions match |
| `GeneralizedMixedEffectsModelFit` | two cbpp encodings, longitudinal binary AGHQ5, longitudinal Poisson AGHQ5, Salamanders NB2, Salamanders Poisson | convergence plus fixed effects, random-effect scale, dispersion where applicable, fitted means, and compatible likelihood quantities |
| `NonlinearMixedEffectsModelFit` | CO2, Indometh, Muscle, Theoph, DNase, ChickWeight | convergence plus fixed effects, covariance, residual scale, conditional curves, and likelihood under an estimator-aware tolerance |

All eighteen rows pass their predeclared release gates. The six nonlinear rows
are reported as `QUALIFIED_PASS`, not as exact parameter replication: R `nlme`
uses PNLS while this paclet optimizes a normalized marginal first-order Laplace
objective. The fitted curves agree within the documented tolerances, including
boundary-safe absolute checks for very small variance components. The exact
sources, formulas, data provenance, comparison quantities, and tolerances are
recorded in `Validation/ADDITIONAL_EXAMPLES.md`; raw R and Wolfram results are
retained beside the generated comparison CSV and JSON summary.

For lme4 Poisson AGHQ, the reported log likelihood differs by an
observation-only `log(y!)` convention. Parameters and fitted means are compared
directly, while normalization is verified independently by density-integral
tests. No incompatible likelihood constants are presented as equal.

## Performance validation

The automatic generalized optimizer was changed only after live benchmarking
and external-result checks. Relative to the earlier simplex-only run on the
same machine:

| Model | Earlier | Final | Reduction |
|---|---:|---:|---:|
| cbpp Laplace | 36.0 s | 28.9 s | 20% |
| cbpp AGHQ9 | 62.7 s | 46.1 s | 26% |
| Poisson exposure AGHQ9 | 110.3 s | 71.2 s | 35% |
| Gamma log-link | 98.2 s | 59.1 s | 40% |

Automatic now begins with quasi-Newton optimization and applies the same
independent scaled-gradient audit as every other fit. A nonconverged result is
continued with deterministic Nelder-Mead refinement. The 6/6 extended
comparison remains covered by the current 295/295 native release gate.

## Reproduce all live comparisons

```sh
Rscript Validation/RunRReferenceSuite.R
Rscript Validation/RunRExtendedReferenceSuite.R
Rscript Validation/RunRAdditionalReferenceSuite.R
Rscript Validation/RunTreatmentTimeRReference.R
/path/to/scientific-python Validation/RunPythonReferenceSuite.py
/path/to/scientific-python Validation/RunTreatmentTimePythonReference.py

/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunWolframLiveGaussianSuite.wls
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunWolframLiveGeneralizedSuite.wls
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunWolframLiveNonlinearSuite.wls
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunWolframLiveInferenceSuite.wls
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunWolframAdditionalReferenceSuite.wls
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunTreatmentTimeWolframReference.wls

/path/to/scientific-python Validation/CompareLiveResults.py
/path/to/scientific-python Validation/CompareExtendedResults.py
/path/to/scientific-python Validation/CompareInferenceResults.py
/path/to/scientific-python Validation/CompareAdditionalResults.py
/path/to/scientific-python Validation/CompareTreatmentTimeReferences.py
```

Each long Wolfram runner uses one bounded task kernel. The package never
launches parallel kernels for fitting or progress reporting.
