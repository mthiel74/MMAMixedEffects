# Third-party data and licence notice

The MMAMixedEffects implementation is distributed under the MIT licence in
`LICENSE`. That licence does **not** replace the licences of the small reference
datasets used to reproduce cross-package tests. Those files remain under their
upstream terms, listed below. The corresponding licence texts are retained in
`LICENSES/`.

These are published teaching or package-validation datasets. They contain
experimental-unit identifiers such as subject, animal, site, batch, or plant
codes, but no names, email addresses, credentials, clinical records, or other
personally identifying information.

## Dataset provenance

| Repository files | Upstream package and version used for this release | Upstream licence |
|---|---|---|
| `Examples/OrangeData.csv`, `Validation/Data/orange.csv`, `loblolly.csv`, and AdditionalData `chickweight.csv`, `co2.csv`, `dnase.csv`, `indometh.csv`, `theoph.csv` | R `datasets` 4.4.1 | Part of R; R is distributed under GPL-2 or GPL-3 |
| Validation/Data `bodyweight.csv`, `orthodont.csv`, `rail.csv`, `soybean-1988-F.csv`, and AdditionalData `machines.csv`, `muscle.csv`, `oats.csv`, `ovary.csv`, `pixel.csv`, `wafer.csv` | `nlme` 3.1-164 | GPL-2.0-or-later |
| Validation/Data `cbpp.csv`, `dyestuff.csv`, `pastes.csv`, `penicillin.csv`, `sleepstudy.csv`, and AdditionalData `cbpp-extra.csv` | `lme4` 2.0-1 | GPL-2.0-or-later |
| AdditionalData `owls.csv` and `salamanders.csv` | `glmmTMB` 1.1.14 | AGPL-3.0-only |
| AdditionalData `dietox.csv` | `geepack` 1.3.13 | GPL-3.0-or-later |
| AdditionalData `glmmadaptive-binary.csv`, `glmmadaptive-poisson.csv`, and `glmmadaptive-zip.csv` | Deterministically generated from documented GLMMadaptive simulation designs; generator provenance is `GLMMadaptive` 0.9-7 | Conservatively treated as GPL-3.0-or-later |
| Validation/Data `gamma-glmm.csv`, `poisson-offset.csv`, `zero-inflated-nbinom2.csv`, `Validation/community-patient-story.json`, and generated comparison/result files | Generated specifically for this project from fixed seeds or fitted-result summaries | Project MIT licence |

The exact export and simulation code is retained in
`Validation/RunRReferenceSuite.R`, `Validation/RunRExtendedReferenceSuite.R`,
and `Validation/RunRAdditionalReferenceSuite.R`. Thus every bundled row can be
regenerated from the named upstream packages rather than trusted as an opaque
download. Model-by-model documentation links and scientific citations are in
`Validation/ADDITIONAL_EXAMPLES.md`.

## Licence files

- `LICENSES/GPL-2.0.txt` applies to GPL-2.0-or-later data sources.
- `LICENSES/GPL-3.0.txt` applies to GPL-3.0-or-later sources and to the R
  datasets under the GPL-3 option.
- `LICENSES/AGPL-3.0.txt` applies to data exported from `glmmTMB`.

Redistribution of the repository must preserve this notice, the relevant
licence files, upstream attribution, and the regeneration scripts. The
third-party datasets are an aggregation of validation fixtures; their licences
do not relicense the independently written MMAMixedEffects kernel source.
