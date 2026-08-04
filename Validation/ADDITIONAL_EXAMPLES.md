# Eighteen additional independent examples

This matrix extends the original live suite with six further examples for each public fitting function. The R runner exports the authoritative package datasets, performs the reference fits, and writes the model-level numerical targets. The Wolfram runner fits the same rows from a clean kernel. Comparisons distinguish exact model matches from approximation or parameter-count differences.

## Gaussian linear mixed models

| Example | Official source | Structure exercised | Primary comparison |
|---|---|---|---|
| Machines | [nlme Machines](https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/Machines.html), [nlme chapter script](https://rdrr.io/cran/nlme/src/inst/scripts/ch01.R) | categorical fixed effects; worker blocks | beta, worker/residual variance, REML likelihood |
| Oats | [nlme Oats](https://stat.ethz.ch/R-manual/R-devel/RHOME/library/nlme/html/Oats.html) | split plot; variety nested in block | beta, both nested variances, residual, likelihood |
| Pixel | [nlme Pixel](https://stat.ethz.ch/R-manual/R-devel/RHOME/library/nlme/html/Pixel.html) | quadratic curve; correlated dog slope; nested side | beta, full covariance, nested variance, predictions |
| Ovary | [nlme Ovary](https://stat.ethz.ch/R-manual/R-devel/RHOME/library/nlme/html/Ovary.html), [chapter 5 script](https://rdrr.io/cran/nlme/src/inst/scripts/ch05.R) | harmonic fixed effects; diagonal random effects; AR(1) residual | beta, variances, phi, likelihood |
| Wafer | [nlme Wafer](https://stat.ethz.ch/R-manual/R-devel/RHOME/library/nlme/html/Wafer.html), [chapter 4 script](https://rdrr.io/cran/nlme/src/inst/scripts/ch04.R) | two-level nested polynomial effects; boundary components | finite convergence, beta, absolute boundary tolerances |
| Dietox | [statsmodels MixedLM example](https://www.statsmodels.org/dev/examples/notebooks/generated/mixed_lm_example.html) | 861 unbalanced rows; correlated pig intercept/slope | beta, covariance, residual, REML likelihood |

## Generalized mixed models

| Example | Official source | Structure exercised | Primary comparison |
|---|---|---|---|
| cbpp probability/weights equivalence | [lme4 cbpp](https://lme4.github.io/lme4/reference/cbpp.html) | grouped binomial encoding and factor coding | fixed/random effects under equivalent encodings |
| cbpp observation-level overdispersion | [lme4 cbpp](https://lme4.github.io/lme4/reference/cbpp.html) | herd plus observation random intercepts | beta, both variances, likelihood |
| GLMMadaptive binary longitudinal model | [GLMMadaptive basics](https://drizopoulos.github.io/GLMMadaptive/articles/GLMMadaptive.html) | same seeded generator and model, release-sized to 30 groups x 6 visits; AGHQ5 | beta, variance, AGHQ likelihood against lme4 |
| GLMMadaptive Poisson longitudinal model | [GLMMadaptive basics](https://drizopoulos.github.io/GLMMadaptive/articles/GLMMadaptive.html) | same seeded generator and model, release-sized to 30 groups x 6 visits; AGHQ5 | beta, variance, likelihood against lme4 |
| Salamanders negative-binomial habitat model | [glmmTMB Salamanders](https://glmmtmb.github.io/glmmTMB/reference/Salamanders.html) | NB2 dispersion; mined habitat effect; site random intercept | beta, variance, dispersion, normalized likelihood |
| Salamanders Poisson habitat model | [glmmTMB Salamanders](https://glmmtmb.github.io/glmmTMB/reference/Salamanders.html) | paired Poisson analysis on the same ecology data | beta, site variance, normalized likelihood |

The official six-model external gate deliberately uses fits that complete under a practical single-kernel release budget. Fixed-probability zero-inflated and hurdle families remain covered by normalization, derivative, prediction, residual, and public-API tests; they are not misrepresented as fitted zero-part regressions.

For the Poisson AGHQ fixture, lme4's `nAGQ > 1` printed likelihood omits the observation-only `log(y!)` constant. The release gate therefore compares its fixed and random estimates, while the normalized Poisson probability mass and likelihood constant are tested directly in `GeneralizedEngineTests.wlt`.

## Nonlinear mixed models

| Example | Official source | Structure exercised | Primary comparison |
|---|---|---|---|
| CO2 uptake | [R CO2](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/zCO2.html), [SSasympOff](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/SSasympOff.html) | asymptotic-offset response; plant heterogeneity | fixed parameters, variance, curves |
| Indometh | [R Indometh](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/Indometh.html), [SSbiexp](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/SSbiexp.html) | biexponential PK; correlated amplitudes | parameters, covariance, concentrations |
| Muscle | [nlme Muscle](https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/Muscle.html), [SSmicmen](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/SSmicmen.html) | Michaelis–Menten; short uneven groups | parameters, variance, half-saturation |
| Theoph | [R Theoph](https://stat.ethz.ch/R-manual/R-patched/library/datasets/html/Theoph.html), [SSfol](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/SSfol.html) | oral PK; dose and time; two random log-parameters | parameters, covariance, peak/AUC predictions |
| DNase | [R DNase](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/DNase.html), [SSlogis](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/SSlogis.html) | logistic response; true near-zero random variance | boundary/singularity behavior and population curve |
| ChickWeight | [R ChickWeight](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/ChickWeight.html) | 50 pooled logistic growth curves | parameters, variance, conditional curves |

For nonlinear models, `nlme` uses PNLS/Lindstrom–Bates optimization while MMAMixedEffects uses a normalized marginal Laplace objective. These rows are labelled `QUALIFIED_PASS`, not exact parity. The gate requires convergence, conditional curves within 5%, residual variance within 10%, log likelihood within 2 units, fixed parameters within 16%, and scale-aware covariance agreement; near-zero components use an absolute 0.01 floor so a scientifically negligible boundary variance is not judged by an unstable relative percentage.

## Files and reproducibility

- `RunRAdditionalReferenceSuite.R` regenerates all reference fits, datasets, numerical targets, and version metadata.
- `RunWolframAdditionalReferenceSuite.wls` fits the same 18 rows in native Wolfram Language.
- `CompareAdditionalResults.py` produces model-level differences and an explicit pass/qualified/fail result.
- `AdditionalData/` contains the exact rows exported from the installed R packages for deterministic republishing; the original scientific and package citations remain required.

Acceptance checks include observation counts, convergence, fixed effects, covariance matrices or boundary-safe absolute checks, residual/dispersion parameters, normalized likelihoods when comparable, and population/conditional predictions where approximation conventions differ.
