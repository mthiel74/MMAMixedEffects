# MMAMixedEffects

Native Gaussian, generalized and nonlinear mixed-effects models for the
Wolfram Language.

MMAMixedEffects extends the fitted-model workflow familiar from
`LinearModelFit` and `GeneralizedLinearModelFit` to clustered, longitudinal,
nested and crossed data. Models are specified with ordinary Wolfram
expressions—there is no R-style formula syntax and no fitting-time dependency
on R, Python, a server or an API.

## Why mixed effects?

Repeated rows from the same patient, school, site, subject, item, animal or
instrument are not independent. Mixed-effects models separate population
effects from structured group-to-group variation, producing honest
uncertainty and useful partially pooled estimates.

## First fit

```wl
Needs["MarcoThiel`MMAMixedEffects`"]; 

fit = MixedEffectsModelFit[
  patientData,
  {1, time, treatment},
  {{1}, patient},
  {time, treatment, patient},
  Method -> "REML"
];

fit["FixedEffects"]
fit["RandomEffects"]
fit["ParameterTable"]
fit[newData]
```

## Breadth at a glance

- Gaussian ML and REML models
- binomial, Poisson, Gamma, negative-binomial, ordinal, beta, hurdle and
  zero-inflated generalized mixed models
- Laplace and adaptive Gauss-Hermite quadrature
- nonlinear mixed-effects models expressed symbolically
- correlated or independent random slopes
- nested and crossed grouping factors
- AR(1), compound-symmetry and other residual correlation structures
- heteroscedastic variance functions, weights, offsets and missing-row audits
- Wald, Satterthwaite and Kenward-Roger inference
- fitted-model properties, conditional and marginal predictions, diagnostics
  and progress reporting

## Validation

The release contains 275 focused Wolfram verification tests and live reference
comparisons with R `lme4`, `nlme`, `glmmTMB`, `lmerTest`, `pbkrtest` and Python
`statsmodels`. External languages are optional validation tools and are never
called while fitting a model.

The installed documentation contains the complete syntax, Details and Options
sections, property reference, applications, diagnostics and many evaluated
examples.
