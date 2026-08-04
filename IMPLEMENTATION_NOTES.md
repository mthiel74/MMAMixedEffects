# Implementation notes

This package is a clean, native Wolfram Language implementation informed by
readable source from `lme4`, `nlme`, `glmmTMB`, `lmerTest`, `pbkrtest`, and
`statsmodels`. It does not translate or call those libraries at runtime.

## Shared representation

For every model, the random effects are represented as

```text
b = Lambda(theta) u,      u ~ N(0, I).
```

The random design `Z` and relative covariance factor `Lambda` are sparse
arrays. A specification such as `{{1,x},subject}` creates a correlated block;
two specifications for the same factor create independent blocks. Crossed
factors concatenate sparse blocks, while `NestedGrouping` creates a stable
composite grouping key.

Likelihood functions are pure in their parameters. Cached objects are limited
to immutable data, symbolic derivatives, grouping indices, sparse patterns,
and quadrature rules. An objective value therefore does not depend on the order
in which an optimizer visits points.

## Gaussian linear engine

The Gaussian engine follows the exact marginal ML/REML likelihood. Independent
residual blocks are whitened first. Determinants and quadratic forms are then
computed with sparse random-effect systems and linear solves; a global dense
`n` by `n` marginal covariance is constructed only for properties and
small-sample inference that explicitly require it.

The residual covariance can combine:

- AR(1), continuous AR(1), compound-symmetry, ARMA, unstructured,
  exponential, Gaussian, or spherical within-block correlation;
- identity, by-level, power, exponential, constant-plus-power, or product
  variance functions;
- inverse-variance observation weights.

Positive covariance parameters use logarithmic coordinates, correlations use
bounded transforms, and zero random-effect standard deviations remain legal
boundary solutions. Data-driven variance starts, deterministic multiple starts,
coordinate polishing, and an adaptive finite-difference convergence audit are
used to distinguish a valid boundary optimum from premature termination.

## Generalized engine

The generalized conditional mode is obtained by penalized iteratively
reweighted least squares. The Laplace objective includes its full normalization
and the conditional random-effect Hessian. Adaptive Gauss-Hermite quadrature is
centered and scaled at the conditional mode, factorized by independent random
components, and evaluated with log-sum-exp. An explicit quadrature-point budget
prevents an accidental combinatorial expansion.

Core exponential families have analytic means, variances, likelihoods, and
working derivatives. Advanced normalized families follow established
`glmmTMB` parameterizations:

```text
NB1:   Var(Y) = mu (1 + phi)
NB2:   Var(Y) = mu (1 + mu/theta)
NB12:  Var(Y) = mu (1 + phi + mu/psi)
```

Beta, beta-binomial, data-scale lognormal, and Student-t families retain their
ancillary parameters in the family association. Zero-inflated and hurdle
families normalize the structural-zero and positive components explicitly.
Numerically stable log transforms and Poisson-limit branches protect rare-event
and large-dispersion calculations.

Generalized weights are frequency weights. Offsets are added on the linear
predictor scale. Conditional, population, and marginal response means are kept
distinct, which is essential for nonlinear links and mixture families.

The automatic generalized optimizer uses quasi-Newton searches for the smooth
interior marginal objective and then applies the same independent
scaled-gradient audit used by the other engines. If that audit fails, a
deterministic Nelder-Mead refinement starts from the best finite quasi-Newton
point. On the live validation matrix this reduces the long GLMM wall times by
roughly 20–40% without changing the external-comparison outcomes. Explicit
optimizer choices disable this automatic selection.

## Nonlinear engine

The nonlinear path was designed after tracing `lme4::nlmer` response updates,
penalized nonlinear least squares, and Laplace construction, together with
`nlme` nonlinear/residual structures. The mean is an ordinary Wolfram
expression. Symbolic `D` derivatives are generated once and evaluated at each
observation and group-specific parameter vector.

Conditional modes are solved by damped penalized Gauss-Newton with step
halving. Fixed nonlinear parameters are dimensionlessly scaled from their
starting values before outer optimization. The marginal objective combines the
Gaussian observation term, standardized random-effect penalty, covariance
normalization, and conditional-Hessian Laplace correction. Adaptive quadrature
uses the same componentwise machinery as the generalized engine when requested.

The outer driver deliberately limits unsafe repeated native derivative-free
optimizer refinements. It first screens deterministic candidates and then
performs one bounded refinement of the best valid candidate. This design was
chosen after repeated optimizer re-entry was found to terminate a headless
Wolfram kernel on the reference nonlinear sequence. The fitted object records
the starts attempted, starts accepted, mode convergence, objective finiteness,
and scaled-gradient score.

## Fixed-effect inference

Normal inference uses the fitted fixed-effect covariance. Gaussian REML models
can additionally request:

- Satterthwaite denominator degrees of freedom from covariance-parameter
  derivatives;
- Kenward-Roger covariance adjustment and moment-matched F scaling.

Derivative step sizes, rank conditions, covariance adjustments, and fallback
diagnostics are retained. A failed small-sample correction does not silently
masquerade as a corrected test.

## Fitted-model interface

All fitting functions return `MixedEffectsModel[association]`. Property access,
prediction, `Normal`, compact notebook summary boxes, warnings, and failure
messages are implemented in the user-facing Wolfram interface. No HTTP endpoint
or external API is involved.

The long-running fitting functions also implement the system
`ProgressReporting`, `EvaluationMonitor`, and `StepMonitor` conventions.
Automatic progress is a temporary dynamic notebook panel and is silent in
headless kernels; progress reporting never starts another kernel.

The object distinguishes:

- conditional predictions using known-group modes;
- population predictions with random effects set to zero;
- marginal response predictions integrated over random effects;
- response, Pearson, and likelihood-based deviance residuals.

## Validation policy

An implementation change is accepted only after focused identity tests,
end-to-end fitted-model tests, live external comparison where applicable, and
process-lifecycle checks. Likelihood constants are compared only when the
external implementation uses the same convention. The validation matrix and
observed tolerances are documented in `VALIDATION.md`.

Automatic parallel kernels are intentionally not used. They add startup and
license cost and previously created stale-process problems. Every release run
uses a single task kernel and audits the process table before and after each
long evaluation.
