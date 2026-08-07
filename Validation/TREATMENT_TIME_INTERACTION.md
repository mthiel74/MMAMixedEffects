# Treatment-by-time longitudinal validation

This release check responds to the suggestion that a longitudinal treatment
example should allow the treatment difference to change with visit and should
use IID observation-level residual errors rather than a deterministic serial
pattern.

## Model and estimand

The generated data contain 24 patients, six visits per patient, and balanced
patient-level treatment assignment. They follow

```text
y_ij = beta_0 + beta_1 time_j + beta_2 treatment_i
       + beta_3 time_j treatment_i + b_i + epsilon_ij,
b_i ~ N(0, tau^2),     epsilon_ij ~ IID N(0, sigma^2).
```

Residual errors are conditionally IID; repeated observations remain
marginally correlated because they share `b_i`. At visit `t`, the treatment
contrast is `beta_2 + t beta_3`. The release gate pre-specifies visit 5.

## Independent implementations

`GenerateTreatmentTimeData.wls` creates
`Data/treatment-time-iid.csv` from a fixed Wolfram random seed. Three programs
fit that exact CSV:

- `RunTreatmentTimeWolframReference.wls` — `MixedEffectsModelFit`;
- `RunTreatmentTimeRReference.R` — `lme4::lmer`;
- `RunTreatmentTimePythonReference.py` — `statsmodels.MixedLM`.

`CompareTreatmentTimeReferences.py` requires agreement for all four fixed
effects, both variance components, REML log likelihood, visit-5 contrast, and
visit-5 standard error. The fixed, likelihood, contrast, contrast-SE, and
relative variance tolerances are respectively `1e-5`, `2e-4`, `1e-5`, `2e-4`,
and `5e-4`.

The current Wolfram estimates are

| Quantity | Estimate |
|---|---:|
| Intercept | 10.29884034 |
| Time | 0.36235828 |
| Treatment | -0.09743371 |
| Treatment x time | 0.30507332 |
| Patient-intercept variance | 3.66801034 |
| Residual variance | 0.33571617 |
| REML log likelihood | -178.04933323 |
| Visit-5 treatment contrast | 1.42793288 |
| Visit-5 standard error | 0.80040216 |

Both external comparisons pass. The row-independent and mixed fits estimate
the same visit-5 mean difference in this balanced example, but the standard
errors differ: 0.5755 versus 0.8004. Treating 144 rows as independent produces
`p = 0.0131`; respecting 24 randomized patients produces `p = 0.0744`.

## Reproduce

From the repository root:

```sh
R_LIBS_USER=/path/to/R/library Rscript Validation/RunTreatmentTimeRReference.R
/path/to/scientific-python Validation/RunTreatmentTimePythonReference.py
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunTreatmentTimeWolframReference.wls
/path/to/scientific-python Validation/CompareTreatmentTimeReferences.py
```

R and Python are optional validation dependencies. They are never called by a
fitting function and are not required to install or use the paclet.
