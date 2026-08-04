# MMAMixedEffects reliability and completeness design

This document is the implementation contract for the next package release. A
feature is not considered implemented merely because an option is accepted: it
must alter the likelihood as documented, expose diagnostics, pass deterministic
unit tests, and agree with at least one independent implementation or a direct
numerical integral on a suitable reference problem.

## Public Wolfram Language interface

The package follows the fitted-model conventions of `LinearModelFit` and
`GeneralizedLinearModelFit`:

```wl
MixedEffectsModelFit[data, fixed, random, vars]
GeneralizedMixedEffectsModelFit[data, fixed, random, vars,
  ExponentialFamily -> family]
NonlinearMixedEffectsModelFit[data, model, starts, random, vars]
```

The existing list specification `{{terms}, group}` remains supported. Multiple
specifications denote crossed random effects, while `NestedGrouping[g1,g2,...]`
constructs an explicit nested grouping key. All fitters return the same
`MixedEffectsModel[...]` head and share the same property protocol.

Standard system options are reused wherever their semantics are identical:
`Weights`, `LinearOffsetFunction`, `MissingDataMethod`, `ExponentialFamily`,
`LinkFunction`, `Method`, `MaxIterations`, `WorkingPrecision`, `AccuracyGoal`,
`PrecisionGoal`, and `ConfidenceLevel`. Package-specific structured options are
used only for concepts without a system equivalent: residual correlation,
variance functions, likelihood approximation, degrees-of-freedom correction,
and new-group prediction.

The fitted object supports:

- `fit["property"]`, `fit[{"property1", "property2", ...}]`
- `fit[x1,x2,...]` for a population prediction
- `fit[Association[...]]` and lists of associations
- explicit conditional, population, and response-scale predictions
- stable associations for grouping-dependent results even when there is one
  grouping factor
- messages for unavailable or statistically inapplicable properties

Core property families mirror official fitted-model functions:

- data and fitted functions
- residuals and diagnostics
- fixed-effect parameter inference
- random-effect estimates and covariance diagnostics
- variance and correlation structures
- predictions and prediction uncertainty
- likelihood, information criteria, comparison and profiling
- convergence, gradient, Hessian, singularity and numerical diagnostics

## Shared data and model representation

All fitters use one immutable internal association containing:

- original rows, included rows, excluded row indices, variable positions
- numeric response, trials/exposure, prior/frequency weights and offset
- sparse fixed design `X` and sparse random design `Z`
- random-effects relative covariance factor `Lambda[theta]`
- grouping factors, levels, component graph and covariance parameter map
- residual whitening operator and its log determinant
- family object, link and inverse-link derivatives
- reproducibility information: package version, Wolfram version, method,
  precision and optimizer settings

Missing values are handled before design construction. `MissingDataMethod ->
"Exclude"` records the exact excluded rows; `"Fail"` emits a targeted message.
Weights must be finite and nonnegative, offsets finite, and family responses
must pass distribution-specific support checks.

## Gaussian linear engine

The model is

```text
y = X beta + Z Lambda(theta) u + epsilon,
u ~ N(0,I), epsilon ~ N(0,R(phi)).
```

The implementation uses sparse penalized least squares and determinant lemmas.
It never materializes the global marginal covariance `V = Z G Z' + R` for the
normal fitting path. Boundary covariance parameters are represented directly;
zero random-effect standard deviations and singular correlations are valid
boundary solutions rather than numerical failures.

Residual covariance is composed as `R = sigma^2 D C D`, where `D` is a variance
function and `C` a correlation structure. Supported structures are independently
testable components:

- independent, AR(1), continuous-time AR(1), compound symmetry
- ARMA(p,q), unstructured within-group, exponential/Gaussian spatial where data
  supply the required ordering or coordinates
- constant, by-level, power, exponential and constant-plus-power variance
  functions, including documented products
- observation weights with the convention `Var(epsilon_i)=sigma^2/w_i`

ML and REML use the same whitened sparse core. Reported log likelihoods include
all normalization and Jacobian terms.

## Generalized engine

The conditional model is

```text
g(mu_i) = x_i' beta + z_i' Lambda(theta) u + offset_i.
```

The response module owns support validation, link functions, log density,
score, curvature, variance, deviance residuals, simulation and response-scale
prediction. Initial families are Gaussian, Binomial, Poisson, Gamma and inverse
Gaussian; the same interface accommodates negative-binomial 1/2/12, beta,
beta-binomial, COM-Poisson, generalized Poisson, Tweedie, Student-t, lognormal,
zero-inflated, hurdle and truncated distributions. A family is only advertised
after normalization, derivatives and simulation are tested.

Penalized iteratively reweighted least squares supplies stable starts. Laplace
uses the actual conditional-mode Hessian, not a Gauss-Newton surrogate. Adaptive
Gauss-Hermite quadrature recentres and rescales nodes at the mode, evaluates
weights with log-sum-exp, and factors independent random-effect components.
Tensor quadrature is used only at safe dimensions; sparse-grid quadrature or an
explicit dimension diagnostic is used otherwise. A requested approximation is
never silently replaced.

## Nonlinear engine

For `y_i = f(x_i, beta, b) + epsilon_i`, symbolic derivatives are compiled to
pure numerical functions where possible. The objective is referentially pure:
no cached beta or random-effect mode is mutated during an objective evaluation.
The conditional Hessian includes the residual-times-second-derivative term.
Laplace and adaptive quadrature share the generalized integration machinery.
Fixed-effect covariance comes from the optimized marginal objective, not the
conditional Gauss-Newton matrix.

The nonlinear engine accepts the same weights, missing-data, residual
correlation and heteroscedastic variance specifications as the Gaussian linear
engine.

## Inference

Wald output always identifies its approximation. Gaussian REML fits support:

- residual/infinite degrees of freedom where explicitly requested
- one- and multi-degree-of-freedom Satterthwaite approximation using covariance
  parameter gradients and their estimated covariance
- first- and second-order Kenward-Roger covariance adjustment and F scaling
- profile-likelihood and parametric-bootstrap intervals/tests

GLMM and nonlinear fits expose asymptotic, profile and bootstrap inference only
where the required theory is implemented. The package does not label a normal
approximation as a t test.

## Numerical diagnostics and performance

Every result stores optimizer termination status, objective history, scaled and
unscaled gradients, Hessian eigenvalues/condition estimate, boundary parameters,
singularity rank, inner-mode convergence, iteration counts and timing. The
`"Converged"` property is computed from documented gates and is never hard-coded.
Unknown option names or invalid method suboptions issue messages rather than
being ignored.

Performance gates include sparse design construction and fits with at least
20,000 observations, crossed factors and many levels. Dense fallback is allowed
only for explicitly small blocks such as an unstructured within-subject residual
matrix, and the fitted object reports when it was used.

## Validation contract

The live validation runner must execute the current Wolfram source and the
current local R/Python reference code in the same run. Stored CSV files are
artifacts, not proof. Each run records source hashes, package versions, commands,
exit status, timestamps, seeds, per-quantity absolute/relative differences and
tolerances.

The release matrix includes at least:

1. random-intercept and random-slope `sleepstudy`
2. crossed `Penicillin`
3. nested `Pastes`
4. weighted Gaussian model with offset
5. missing-row exclusion and failure modes
6. `Ovary` AR(1) and continuous AR(1)
7. `Orthodont` compound symmetry
8. `BodyWeight` by-level heteroscedasticity
9. `Dialyzer` power variance
10. combined residual correlation and variance function
11. `cbpp` binomial GLMM, Laplace and adaptive quadrature
12. Poisson rates with exposure offset
13. crossed item/subject binomial data
14. Gamma and inverse-Gaussian GLMMs
15. negative-binomial overdispersion
16. zero-inflated and hurdle counts
17. `Orange`, `Loblolly` and `Soybean` nonlinear models
18. a small nonlinear model checked by direct numerical integration
19. one- and multi-df Satterthwaite contrasts
20. Kenward-Roger small-sample examples
21. boundary/singular random effects
22. prediction for known and unseen groups
23. simulation, refitting and bootstrap reproducibility
24. profile likelihood and model comparison
25. a 20,000-row sparse scaling test

Independent agreement is checked against readable source from `lme4`, `nlme`,
`glmmTMB`, `lmerTest`, `pbkrtest` and `statsmodels`, and against direct numerical
calculations where package conventions differ.

## Documentation and publication gates

Reference notebooks follow the actual structure of official Wolfram reference
pages: usage signatures; detailed mathematical model; data forms; a three-column
options table; categorized properties; runnable Basic Examples; nested Scope;
Generalizations & Extensions; one subsection per option; Applications;
Properties & Relations; Possible Issues; Neat Examples; See Also; Tech Notes;
Guides; metadata and searchable keywords. Every displayed output is a real
evaluated output.

The Community notebook is a separate educational article. It opens with an
animation showing why treating repeated patient measurements as independent can
change a treatment decision, derives the Gaussian, generalized and nonlinear
models, and develops real examples from naive fit through diagnostics and
validation. The evaluated notebook, hero GIF/still and PDF are inspected
visually before delivery.

## Release rule

No feature appears in usage text, documentation, the Community article or the
release summary until its implementation, focused tests, live comparison and
visual output checks all pass. Known statistical or numerical restrictions are
reported explicitly rather than hidden by a fallback.
