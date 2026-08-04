# Brainstorm and source-level improvement audit

This audit compares implementation ideas visible in the local readable source
trees for `lme4`, `nlme`, `glmmTMB`, `lmerTest`, `pbkrtest`, and `statsmodels`.
Items are separated into release requirements and candidates so an attractive
idea cannot silently become an unvalidated feature claim.

## What to combine

No single reference package covers the whole target. The useful synthesis is:

- `lme4`: standardized random effects, relative covariance factor, sparse
  penalized least squares, modular response/predictor machinery, Laplace and
  adaptive quadrature conventions.
- `nlme`: explicit residual correlation (`corStruct`) and heteroscedastic
  variance (`varFunc`) components for Gaussian linear and nonlinear models.
- `glmmTMB`: normalized family modules, dispersion parameters, zero inflation,
  hurdle/truncated responses, and a clean separation between conditional,
  dispersion and zero-inflation predictors.
- `lmerTest`: covariance-parameter derivatives and Satterthwaite contrast
  inference.
- `pbkrtest`: Kenward-Roger covariance adjustment and moment-matched F tests.
- `statsmodels`: Python-accessible independent likelihood and parameterization
  checks, variance-component formulas, and transparent result objects.
- Wolfram Language: symbolic differentiation, sparse arrays, exact expression
  handling, distribution objects, numerical integration, fitted-model property
  idioms, notebook documentation and integrated visualization.

## Validated architectural decisions

1. Represent random effects as `b = Lambda(theta).u`, `u ~ N(0,I)`.
2. Build `Z` and block-diagonal `Lambda` as `SparseArray` objects.
3. Whiten independent residual blocks and use determinant/Woodbury identities;
   do not form a global dense marginal covariance during ordinary fitting.
4. Treat zero random-effect standard deviations as legal boundary values.
5. Keep conditional objectives pure. Warm starts may be proposed by an outer
   driver, but a likelihood value may not depend on evaluation order.
6. Include normalization constants in every likelihood so AIC, BIC and
   cross-package comparisons are meaningful.
7. Calculate GLMM/nonlinear conditional Hessians from the actual conditional
   objective, including inverse-link and nonlinear-model second derivatives.
8. Factor adaptive quadrature by independent components and use log-sum-exp.
9. Return an explicit `Failure` when a requested tensor grid exceeds its budget;
   never replace AGHQ with Laplace silently.
10. Separate optimizer termination, gradient/Hessian quality and statistical
    singularity in the convergence report.
11. Keep row inclusion/exclusion indices and prediction population explicit.
12. Use stable association-valued random/group properties for one and many
    grouping factors.

## Built-ins that simplify and strengthen the implementation

- `SparseArray` for random designs, relative covariance factors and penalized
  systems.
- `LinearSolve` instead of explicit inverses in likelihood and prediction code.
- `CholeskyDecomposition` for positive-definite log determinants and whitening.
- `SingularValueList`, `MatrixRank` and `PseudoInverse` only in diagnostics or
  small inference matrices where rank deficiency is part of the problem.
- symbolic `D` for nonlinear first and second derivatives; finite differences
  are validation/fallback tools and report their step sizes.
- `FindMinimum` for smooth interior optimization, with `NMinimize` or an
  explicitly bounded derivative-free method for covariance boundaries.
- `NIntegrate` as a scalar/micro-dimensional likelihood oracle in tests.
- Wolfram distribution `PDF`, `CDF`, `RandomVariate` and `LogGamma` identities
  as independent checks for family normalizations.
- `Association` and `Failure` for structured outputs and targeted diagnostics.
- `VerificationTest`, `TestReport` and deterministic seeds for executable
  validation.
- `Compile` only after numerical equivalence tests; compiled and uncompiled
  paths must return the same objective and derivatives within tolerance.

## Performance work, ordered by expected value

1. Profile model construction, objective evaluation and optimizer calls
   separately.
2. Preserve sparse matrices through whitening and penalized solves.
3. Reuse immutable symbolic derivatives, grouping indices, sparsity patterns
   and quadrature rules; never cache parameter-dependent objective state.
4. Factor disconnected random-effect components before quadrature.
5. Use banded/recursive solves for AR/ARMA blocks when block sizes justify it.
6. Provide analytic gradients for covariance parameters after the likelihood
   is validated; compare each derivative to central differences.
7. Add a compiled response-density/vector derivative path for large GLMMs.
8. Evaluate whether Wolfram's sparse direct solver or block Schur complement is
   faster by dimensions and choose from measured thresholds.
9. Add reproducible benchmarks at 1k, 20k and 100k observations, reporting
   construction time, fit time, peak memory, iterations and objective calls.
10. Consider LibraryLink only if profiling shows a persistent response-loop
    bottleneck after compiled Wolfram code; it is not a prerequisite for a
    correct native implementation.

Automatic parallel kernels are deliberately not a default optimization: they
increase startup cost, consume licenses and previously caused stale-kernel
problems in this project. Parallel quadrature may be an explicit opt-in only
after process-lifecycle tests.

## Feature ideas that materially improve usefulness

- known-group, population and new-group prediction with distinct uncertainty
  semantics
- prediction intervals integrating over random effects and response noise
- simulation from fitted models, refitting and parametric bootstrap
- likelihood profiling and one/two-dimensional profile plots
- posterior conditional covariance for random effects and shrinkage diagnostics
- influence by observation and by group, leave-one-group-out diagnostics
- singular-fit decomposition showing which random-effect directions collapsed
- dispersion and zero-inflation submodels with their own fixed/random predictors
- ordinal/cumulative-link mixed models
- survival/frailty and censored-response mixed models
- multivariate responses and correlated random effects across outcomes
- spatial Matérn and Gaussian-process random effects using sparse precision
  approximations
- automatic centering/scaling suggestions without silently changing the model
- formula-to-native-expression migration helpers for users coming from R
- `Dataset`-friendly summaries and interactive residual/group diagnostics
- exact provenance bundle: data hash, source hash, package/runtime versions,
  options and random seed embedded in the fitted object

## Validation gates for any optimization

An optimization is merged only when:

1. focused mathematical identity tests pass;
2. objective, gradient, estimates and log likelihood agree with the previous
   correct path on the validation matrix;
3. at least one live R/Python or direct-integration check passes;
4. singular/boundary and invalid-input cases still produce correct diagnostics;
5. measured runtime or memory improves on a named benchmark;
6. the optimized path does not spawn unmanaged kernels or processes.

## Claims the package must avoid

- “Converged” based only on a returned optimizer expression.
- “Exact” for Laplace or finite-node quadrature.
- “Kenward-Roger” outside its implemented Gaussian REML scope.
- “t test” when denominator degrees of freedom were not calculated.
- comparable likelihoods when reference packages omit or change constants.
- adaptive quadrature when the requested grid was silently reduced.
- scalable sparse fitting when a global dense `n x n` matrix was constructed.
- live external validation when only a previously generated CSV was read.
