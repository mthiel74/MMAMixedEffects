# MMAMixedEffects 1.2.3 release verification

Verified on 7 August 2026 with Wolfram Language 15.0.1 for macOS ARM.

## Release gates

- Native Wolfram tests: **285 passed, 0 failed**. The 10 new tests cover the
  treatment-by-time IID longitudinal example; all 275 prior tests also pass.
- Dedicated live treatment-by-time comparisons: **2 passed, 0 failed**, using
  R `lme4` and Python `statsmodels` against the same 144-row CSV.
- Every comparison checks all four fixed effects, random-intercept variance,
  residual variance, REML log likelihood, visit-5 contrast, and visit-5
  standard error with predeclared tolerances.
- Documentation structure: all six symbol pages pass the official-style
  section/style audit, and the guide builds successfully.
- Paclet build: all seven documentation notebooks built successfully and
  `MMAMixedEffects-1.2.3.paclet` was produced from an anonymous temporary
  staging path. The final archive contains no personal build path or secret
  pattern.
- Built-paclet smoke: version 1.2.3 loaded from `Release/PacletFinal`; Gaussian,
  generalized, and nonlinear fits returned fitted objects, numeric predictions,
  convergence reports, and the expected public symbols.
- A disposable publisher-qualified conversion to
  `MarcoThiel/MMAMixedEffects` passed its namespace audit and fresh Gaussian,
  generalized, and nonlinear smoke fits. No online submission was performed.

## Community follow-up

`Community/MMAMixedEffectsTreatmentTimeFollowUp.nb` is a new, separate,
evaluated post. The original Community notebook and its builder retain their
pre-change SHA-256 hashes.

The five-page PDF was exported directly from Wolfram, rasterized, and visually
inspected. It contains labelled trajectories, a readable visit-specific
contrast plot, a decision table, the cross-library results table, equations,
and reproduction commands. Text extraction found no `$Failed`, missing-key
messages, serialized `TagBox` text, or literal Greek placeholder names. The
automated Community audit passes every required content and artifact check.

## Statistical interpretation

The observation-level residuals are seeded IID Gaussian draws. Observations
within a patient are nevertheless marginally dependent through their shared
random intercept. The interaction estimate is approximately 0.3051 response
units per visit.

At visit 5, the row-independent and mixed models estimate the same balanced-
design contrast (1.4279), but their standard errors are 0.5755 and 0.8004.
Consequently the row-independent calculation reports p=0.0131 while the
cluster-aware model reports p=0.0744. The post explicitly distinguishes the
interaction, the time-zero treatment coefficient, and the pre-specified
visit-specific estimand.

## External-reference interpretation

R and Python are optional validation dependencies only. They are not called by
the package and are not required at installation or fitting time. The two
external implementations agree with Wolfram within 1e-5 for fixed effects,
5e-4 relative for variance components, 2e-4 for log likelihood, 1e-5 for the
contrast, and 2e-4 for its standard error.

No fitting-engine code changed in 1.2.3. The version updates the example,
documentation, validation evidence, tests, and built paclet only after the
existing implementation passed all new and existing gates.

## Process hygiene

All Wolfram builds and tests were serialized. The final process audit found no
running `WolframKernel`, `wolframscript`, `WolframScript`, or `MathKernel`
processes.
