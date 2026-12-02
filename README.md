# MMA MixedEffects

`MMAMixedEffects` 1.2.5 is a native Wolfram Language package for Gaussian,
generalized, and nonlinear mixed-effects models. Models are written with
ordinary Wolfram expressions; no R formula syntax is introduced. Fitting and
prediction run locally in the Wolfram kernel and do not require R, Python, a
web service, an API key, or a network connection.

## Install and load

```wl
PacletDirectoryLoad["/path/to/MMA MixedEffects"];
Needs["MMAMixedEffects`"];
```

The three fitting functions return the same `MixedEffectsModel` object and
property interface:

- `MixedEffectsModelFit` for Gaussian linear mixed models;
- `GeneralizedMixedEffectsModelFit` for generalized mixed models;
- `NonlinearMixedEffectsModelFit` for nonlinear Gaussian mixed models.

Each row of `data` contains the variables listed in `vars`, followed by the
response. Association-valued rows are not required.

## Gaussian mixed models

```wl
fit = MixedEffectsModelFit[
  data,
  {1, day},
  {{1, day}, subject},
  {day, subject},
  Method -> "REML"
];
```

This is the Wolfram-expression counterpart of `reaction ~ day + (day | subject)`.
Independent random-effect blocks are supplied as separate specifications:

```wl
independentFit = MixedEffectsModelFit[
  data, {1, day},
  {{{1}, subject}, {{day}, subject}},
  {day, subject}
];
```

For longitudinal treatment data, include a treatment-by-time term when the
scientific question allows the treatment difference to change over visits:

```wl
fit = MixedEffectsModelFit[
  patientData,
  {1, time, treatment, time treatment},
  {{1}, patient},
  {time, treatment, patient},
  Method -> "REML"
];

c[t_] := {0., 0., 1., t};
delta[t_] := c[t].Values[fit["FixedEffects"]];
se[t_] := Sqrt[c[t].fit["FixedEffectCovariance"].c[t]];
```

The treatment main effect is then the contrast at time zero, not an overall
treatment effect. A visit-specific estimand is `delta[t]`. The reproducible
IID-residual example, its separate evaluated Community follow-up, and live
comparisons with R `lme4` and Python `statsmodels` are in
`Validation/TREATMENT_TIME_INTERACTION.md` and
`Community/MMAMixedEffectsTreatmentTimeFollowUp.nb`.

Crossed and explicitly nested factors use the same list syntax:

```wl
crossedFit = MixedEffectsModelFit[
  data, {1, condition},
  {{{1}, participant}, {{1}, item}},
  {condition, participant, item}
];

nestedFit = MixedEffectsModelFit[
  data, {1, time},
  {{{1}, school}, {{1}, NestedGrouping[school, classroom]}},
  {time, school, classroom}
];
```

Gaussian models support exact ML and REML likelihoods, inverse-variance
observation weights, offsets, automatic listwise missing-data exclusion or
strict rejection, correlated random effects, and residual structures. The
residual correlation choices include AR(1), continuous AR(1), compound
symmetry, ARMA, unstructured, exponential, Gaussian, and spherical forms.
Heteroscedastic standard deviations can use by-level, power, exponential,
constant-plus-power, and product variance functions.

```wl
serialFit = MixedEffectsModelFit[
  data, {1, time}, {{1}, patient}, {time, patient},
  ResidualCorrelation -> {"AR1", Automatic},
  ResidualGrouping -> patient,
  ResidualCovariate -> time,
  VarianceFunction -> {"Power", Automatic},
  VarianceCovariate -> time
];
```

Fixed-effect inference can use the normal approximation, Satterthwaite
denominator degrees of freedom, or Kenward-Roger covariance adjustment:

```wl
fit = MixedEffectsModelFit[
  data, {1, day}, {{1, day}, subject}, {day, subject},
  DegreesOfFreedomMethod -> "KenwardRoger"
];
fit["ParameterTableEntries"]
```

## Generalized mixed models

```wl
glmm = GeneralizedMixedEffectsModelFit[
  data, {1, period2, period3, period4}, {{1}, herd},
  {period2, period3, period4, herd},
  ExponentialFamily -> "Binomial",
  Trials -> trials,
  LinkFunction -> "Logit",
  LikelihoodApproximation -> "Laplace"
];
```

Use `LikelihoodApproximation -> "AdaptiveGaussHermite"` with
`QuadratureOrder -> q` for adaptive Gauss-Hermite quadrature. A requested grid
that exceeds `MaxQuadraturePoints` returns an explicit failure instead of
silently falling back to Laplace.

Built-in response families include Gaussian, binomial, Poisson, Gamma,
inverse Gaussian, negative-binomial 1, negative-binomial 2,
negative-binomial 1/2, beta, beta-binomial, lognormal, and Student-t.
Zero-inflated and hurdle count distributions are constructed explicitly:

```wl
zi = MixedEffectsFamily[
  ZeroInflatedFamily[
    <|"Family" -> "NegativeBinomial2", "Size" -> 2.5|>,
    .18
  ]
];

ziFit = GeneralizedMixedEffectsModelFit[
  data, {1, x}, {{1}, site}, {x, site},
  ExponentialFamily -> zi,
  LinearOffsetFunction -> Log[exposure]
];
```

Weights in generalized models are frequency weights. Binomial trial counts and
offsets can be scalars, vectors, functions, or expressions in the model
variables. Normalizing constants are retained in implemented likelihoods so
that information criteria are meaningful within a fixed likelihood convention.

## Nonlinear mixed models

The nonlinear mean is an ordinary symbolic Wolfram expression. Starting rules
identify the nonlinear fixed parameters, while the random specification says
which parameters vary among groups.

```wl
nlfit = NonlinearMixedEffectsModelFit[
  orangeData,
  asym/(1. + Exp[(xmid - age)/scal]),
  {asym -> 200., xmid -> 725., scal -> 350.},
  {{asym}, tree},
  {age, tree},
  OptimizationStarts -> 3
];
```

Symbolic first and second derivatives are generated once and reused. The
conditional modes are solved by penalized nonlinear least squares, and the
marginal objective uses the requested Laplace or adaptive Gauss-Hermite
approximation. Multiple crossed or nested grouping factors, observation
weights, offsets, missing-data handling, and the Gaussian residual correlation
and variance-function options are shared with `MixedEffectsModelFit`.

## Inspect, predict, and diagnose

```wl
fit["FixedEffects"]
fit["ParameterTableEntries"]
fit["RandomEffectsByFactor"]
fit["RandomEffectCovariances"]
fit["ConditionalPredictedResponse"]
fit["PopulationPredictedResponse"]
fit["MarginalPredictedResponse"]
fit["PearsonResiduals"]
fit["DevianceResiduals"]
fit["LogLikelihood"]
fit["AIC"]
fit["ConvergenceReport"]
fit["Properties"]
Normal[fit]
```

Predict with positional values or an Association:

```wl
fit[{5., "subject-01"}]
fit[<|day -> 5., subject -> "subject-01"|>]
fit[<|day -> 5., subject -> "new"|>, IncludeRandomEffects -> False]
```

Known levels receive conditional predictions. By default, a new level receives
the population prediction; `NewGroupAction -> "Fail"` requests strict failure.
The fitted object retains included and excluded row indices, design matrices,
parameter estimates, likelihood diagnostics, singular-fit diagnostics, and the
scaled-gradient convergence audit.

## Progress and long fits

Long fits show a temporary native notebook panel by default. It reports the
current fitting stage, uncached marginal-objective evaluations, the best
objective reached, the active deterministic start, and elapsed time. No panel
is created in a command-line or script kernel.

```wl
fit = GeneralizedMixedEffectsModelFit[
  data, {1, x}, {{1}, subject}, {x, subject},
  ExponentialFamily -> "Poisson",
  ProgressReporting -> True
];
```

Use `ProgressReporting -> False` to suppress the panel. The standard
`EvaluationMonitor` and `StepMonitor` options support programmatic monitoring;
as with other Wolfram numerical functions, use `RuleDelayed` for side effects:

```wl
Reap[
  fit = GeneralizedMixedEffectsModelFit[
    data, {1, x}, {{1}, subject}, {x, subject},
    ExponentialFamily -> "Poisson",
    EvaluationMonitor :> Sow[AbsoluteTime[]]
  ]
]
```

## Numerical design

Random effects use the standardized representation `b = Lambda(theta).u` with
`u` standard normal. Random designs and covariance factors remain sparse.
Gaussian likelihood evaluation uses block whitening, determinant identities,
and linear solves instead of routinely constructing a dense observation-level
covariance matrix. Boundary variance estimates are legal and are reported as
singular fits rather than optimizer failures.

Nonlinear and generalized likelihoods are approximations when Laplace or finite
quadrature is selected; the chosen method and quadrature settings are retained
in the model. Convergence is not inferred solely from an optimizer return value:
the package records finite-objective, conditional-mode, scaled-gradient, and
curvature checks separately.

For generalized models, `OptimizationMethod -> Automatic` begins with a
quasi-Newton search because live reference benchmarks showed 20–40% lower wall
time than simplex-only optimization on the long binomial, Poisson, and Gamma
cases. If the strict convergence audit is not satisfied, the fit automatically
continues with deterministic Nelder-Mead refinement. An explicit
`OptimizationMethod` always takes precedence.

## Tests, validation, and documentation

Run all native verification tests from a fresh kernel:

```sh
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script "/path/to/MMA MixedEffects/Tests/RunAllTests.wls"
```

`Validation/` contains reproducible live reference runners for R (`lme4`,
`nlme`, `glmmTMB`, `lmerTest`, and `pbkrtest`), Python (`statsmodels`), and the
native Wolfram package. The comparison tables include correlated, independent,
crossed, nested, generalized, residual-correlation, heteroscedastic, nonlinear,
and small-sample-inference cases. R and Python are validation tools only and are
never runtime dependencies.

The native gate contains 342 checks. Forty-seven of them, in
`Tests/HardeningTests.wlt`, compare each fast path with the reference path it
replaces and pin the 1.2.5 bug fixes. Twenty are dedicated to the
treatment-by-time example: ten core regression checks and ten additional
robustness checks covering exact IID regeneration, patient-level assignment,
row and group-label invariance, time centering, all six visit contrasts,
sensitivity models, explicit missing-row handling, and small-sample agreement
with R. Visit 5 is an explicitly defined illustrative estimand in this
synthetic example, not a claim of protocol pre-specification.

The evaluated walkthrough is `Demo/MMAMixedEffectsDemo.nb`. Official-style
function pages are under `Documentation/English/ReferencePages/Symbols`, and
the overview guide is under `Documentation/English/Guides`. The release
workflow exports the evaluated notebooks to PDF and visually inspects every
page before delivery.

## Reproducibility and interpretation

ML likelihoods can be compared only when response data and likelihood
normalization conventions agree. REML likelihoods should be compared only for
models with the same fixed-effect design. In generalized models, some external
packages report adaptive-quadrature objectives with different additive
constants; the validation suite compares parameters and uses constants-inclusive
likelihood comparisons only where conventions match.

The included Orange data are the standard R `datasets::Orange` growth data and
are provided for the documented nonlinear benchmark.

Reference datasets used by the cross-package tests retain their upstream
licences and attribution. See `THIRD_PARTY_DATA.md` and `LICENSES/`; the project
MIT licence does not override those terms.
