# MMAMixedEffects 1.2.5 release verification

Verified on 2 December 2026 with Wolfram Language 15.0.1 for macOS ARM.

## Release gates

- Native Wolfram tests: **342 passed, 0 failed** (`Tests/RunAllTests.wls`):
  324 computed verification tests plus 18 status checks on the stored
  reference-comparison table. 47 of them are new in
  `Tests/HardeningTests.wlt`.
- Documentation build (`Documentation/BuildDocumentation.wls`): **126 inputs
  evaluated on six reference pages, 0 problems**. The build also audits every
  documented option and default against `Options[...]` and every documented
  property against a fit.
- Documentation re-evaluation in a fresh kernel
  (`Documentation/CheckDocumentationExamples.wls`): **126 Input cells, 106
  Output cells, 12 shown messages, 0 problems**.
- Documentation structure (`Documentation/CheckDocumentationStructure.wls`):
  6 pages pass.
- Demonstration notebook (`Demo/CheckDemoNotebook.wls`): 66 Input cells, 43
  Output cells, 17 converged fits, 0 problems.
- In-product documentation build: 7 notebooks. Paclet build and
  `Release/SmokeBuiltPaclet.wls`: pass.
- Kernel-termination regression: the sequence of adaptive-quadrature nonlinear
  fits that terminated the kernel before the fix (see RELEASE_NOTES.md) runs
  to completion, six fits in one session, and
  `hardening-*-no-dense-times-sparse-product` tests assert that the engines
  never form the product that triggers the Wolfram 15.0.1 defect.
- Checksums of the archive, notebooks, and PDFs are in `Release/SHA256SUMS.txt`.

## Not re-run for 1.2.5

- The live R and Python reference comparisons were not re-run; the stored
  comparison tables from 1.2.4 are checked by the 18 status tests, and a
  16-model before/after suite agreed with the 1.2.4 engine to optimizer
  tolerance before the bug fixes listed in the release notes.
- `Community/MMAMixedEffectsCommunityPost.nb` is the article published for
  version 1.2.1 and was not rebuilt. It is written in the earlier style, with
  outputs supplied by its build script.

# MMAMixedEffects 1.2.4 release verification

Verified on 7 August 2026 with Wolfram Language 15.0.1 for macOS ARM.

## Release gates

- Native Wolfram tests: **295 passed, 0 failed**. The release adds 10
  adversarial treatment-by-time robustness and inference tests to the 285-test
  1.2.3 gate.
- Explicit original-functionality spot checks: **96 passed, 0 failed** across
  the Gaussian/generalized public API (45), nonlinear public API (19), and
  inference interface (32). The full gate also confirms every other maintained
  regression test.
- Dedicated live treatment-by-time comparisons: **2 model comparisons and 4
  small-sample-inference comparisons passed, 0 failed**, using R `lme4`,
  `lmerTest` and `pbkrtest`, plus Python `statsmodels`, against the same
  144-row CSV.
- The live gate checks the data MD5 and software metadata; all four fixed
  effects; the full 4-by-4 fixed-effect covariance; both variance components;
  REML log likelihood; interaction uncertainty; and all six visit-specific
  contrasts and standard errors. Satterthwaite and Kenward-Roger degrees of
  freedom, intervals, and p-values are checked independently against R.
- Three native sensitivity fits converged without singularity: the documented
  random-intercept model, random intercept plus slope, and categorical-visit
  random-intercept model.
- Documentation structure: all six symbol pages pass the official-style
  section/style audit, and the guide builds successfully.
- Paclet build: all seven documentation notebooks built successfully and
  `MMAMixedEffects-1.2.4.paclet` was produced from an anonymous temporary
  staging path. The final archive contains no personal build path, Dropbox
  link, or credential/secret pattern.
- Built-paclet smoke: version 1.2.4 loaded from `Release/PacletFinal`;
  Gaussian, generalized, and nonlinear fits returned fitted objects, numeric
  predictions, convergence reports, and the expected public symbols.
- A disposable publisher-qualified conversion to
  `MarcoThiel/MMAMixedEffects` passed its namespace audit and fresh Gaussian,
  generalized, and nonlinear smoke fits. The official build was published as
  Paclet Repository submission **0643**. The public 1.2.4 server build was then
  installed after a forced site refresh and passed the same fresh-kernel smoke
  checks.

## Community follow-up

`Community/MMAMixedEffectsTreatmentTimeFollowUp.nb` is a new, separate,
evaluated post. The original Community notebook and its builder retain their
pre-change SHA-256 hashes.

The follow-up loads the checked-out source before its first fit and contains no
online `PacletInstall`, preventing a fresh evaluation from silently using an
older repository release. Its comparison counts are derived from the current
validation artifacts rather than hard-coded. The automated audit confirms the
loader order, output and graphics cells, required statistical wording, and
release metadata.

The final six-page PDF was exported as four bounded Wolfram-rendered sections,
merged, rasterized, and visually inspected page by page. Labels and ticks are
readable, the interaction and sensitivity tables fit within their pages, the
Greek mathematical notation renders correctly, and text extraction contains
no `$Failed`, missing-key message, serialized box text, or unevaluated helper.

Section 5 now reports evaluated random-slope and categorical-visit sensitivity
fits. It explains that these are useful LMM sensitivity analyses but are not a
substitute for a residual-only regulatory MMRM specification.

## Statistical interpretation

The observation-level residuals are seeded IID Gaussian draws. Observations
within a patient are nevertheless marginally dependent through their shared
random intercept. The interaction estimate is approximately 0.3051 response
units per visit.

At visit 5, the row-independent and mixed models estimate the same balanced-
design contrast (1.4279), but their standard errors are 0.5755 and 0.8004.
Consequently the row-independent normal-Wald calculation reports p=0.0131
while the cluster-aware normal-Wald calculation reports p=0.0744. The
Kenward-Roger result is also reported and independently checked. The post
distinguishes the interaction, the time-zero treatment coefficient, and the
illustrative visit-specific estimand.

## External-reference interpretation

R and Python are optional validation dependencies only. They are not called by
the package and are not required at installation or fitting time. R and Python
agree with Wolfram within the predeclared tolerances for every checked model
quantity. The dataset MD5 is
`b3c56d4ca1cfc0adb894aea34d9b567e` in every implementation.

No fitting-engine code changed in 1.2.4. The version strengthens the example,
validation, tests, reproducibility, documentation metadata, and release
evidence after the existing implementation passed all new and prior gates.

## Process hygiene

Model-fitting gates used bounded Wolfram kernels. A pathological whole-notebook
PDF paginator and a failed sandboxed paclet builder were identified and stopped;
the replacement section-bounded PDF export completed in seconds. The final
process audit found no task kernel or stale `wolframscript` launcher. The user's
active notebook kernel and Wolfram AgentTools servers were not interrupted.
