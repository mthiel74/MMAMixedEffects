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
contrast is `beta_2 + t beta_3`. The synthetic demonstration explicitly
defines visit 5 as its illustrative final-visit estimand; this is not a claim
of protocol pre-specification.

## Independent implementations

`GenerateTreatmentTimeData.wls` creates
`Data/treatment-time-iid.csv` from a fixed Wolfram random seed. Three programs
fit that exact CSV:

- `RunTreatmentTimeWolframReference.wls` — `MixedEffectsModelFit`;
- `RunTreatmentTimeRReference.R` — `lme4::lmer`;
- `RunTreatmentTimePythonReference.py` — `statsmodels.MixedLM`.

`CompareTreatmentTimeReferences.py` verifies the data MD5 and software
versions, then requires agreement for all four fixed effects, the complete
4-by-4 fixed-effect covariance matrix, both variance components, REML log
likelihood, interaction uncertainty, and every visit-specific contrast and
standard error. It also compares Satterthwaite and Kenward-Roger estimates,
standard errors, degrees of freedom, intervals, and p-values with R
`lmerTest`/`pbkrtest`. All tolerances are declared in the comparison program
and recorded in `treatment-time-summary.json`.

`RunTreatmentTimeSensitivity.wls` adds converged random-slope and categorical-
visit sensitivity fits. These are longitudinal LMM checks, not a relabelling
of the demonstration as a residual-only regulatory MMRM.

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
`p = 0.0131`; respecting 24 patients assigned at patient level produces
`p = 0.0744` with normal-Wald inference and `p = 0.0874` with Kenward-Roger
degrees of freedom. The interaction has estimate 0.3051, SE 0.0565, and
Kenward-Roger `p = 3.58e-7`.

## Reproduce

From the repository root:

```sh
R_LIBS_USER=/path/to/R/library Rscript Validation/RunTreatmentTimeRReference.R
/path/to/scientific-python Validation/RunTreatmentTimePythonReference.py
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunTreatmentTimeWolframReference.wls
/Applications/Wolfram.app/Contents/MacOS/WolframKernel -noprompt \
  -script Validation/RunTreatmentTimeSensitivity.wls
/path/to/scientific-python Validation/CompareTreatmentTimeReferences.py
```

R and Python are optional validation dependencies. They are never called by a
fitting function and are not required to install or use the paclet.
