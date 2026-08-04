# Public release audit

Audit date: 4 August 2026.

## Security and privacy

- Gitleaks 8 directory/archive scan: **PASS**, 20.40 MB scanned, no leaks.
- Independent high-signal token/key/private-key/password patterns: **PASS**,
  no matches.
- Absolute macOS home/temp path scan across publishable files and the built
  paclet: **PASS**; no account-specific home or temporary-directory paths
  remain.
- The documentation search index was rebuilt from a neutral temporary path so
  it does not disclose the author account or project location.
- Data-column inspection found experimental-unit codes only; no names, email
  addresses, clinical records, credentials, or other personal identifiers.

## Data redistribution

- Every non-synthetic data file is mapped to its source package and release in
  `THIRD_PARTY_DATA.md`.
- Exact R export/generation scripts are retained under `Validation/`.
- GPL-2, GPL-3, and AGPL-3 licence texts are retained under `LICENSES/`.
- Official CRAN package records confirm: lme4 and nlme are GPL-2-or-later;
  glmmTMB is AGPL-3; geepack and GLMMadaptive are GPL-3-or-later. The official
  R licence page confirms R is GPL-2 or GPL-3.
- The project MIT licence explicitly does not override upstream dataset terms.

## Community artifact

- The latest Community notebook exports to a 19-page A4 PDF.
- Tables previously using 8-point type now use 10-point type; overview and
  compact audit tables use 11-12 point type.
- The decision table begins on a clean page; dense comparison headers no longer
  wrap pathologically.
- All 19 pages were rendered at 144 DPI and inspected, including every
  table-bearing page. An independent Claude CLI review found the page-7
  "items" label clipped at the diagram boundary; the label position, graphic
  padding, and size were corrected and the affected page was re-rendered.
- No table, figure, legend, label, or tick is clipped in the corrected export.
- The final continuous 19-page export passed extracted-text scans, 144-DPI
  all-page inspection, targeted full-resolution page inspection, and the
  Community structural checker (20/20; 61 stored graphics; 25 stored outputs).
- The Maya narrative and all patient measurements are explicitly identified as
  original fictional and synthetic project material. The Orange section is
  introduced as a deliberate public nonlinear benchmark and the transition
  returns explicitly to Maya's decision.

## Paclet

- The neutral-path MMAMixedEffects 1.2.1 paclet build completed with 7/7
  documentation pages and zero failed documentation files.
- The built-paclet smoke suite passed package loading, version, public symbols,
  Gaussian, generalized, and nonlinear fits and predictions, and convergence
  diagnostics.
- The official Repository converter produced the publisher-qualified candidate
  `MarcoThiel/MMAMixedEffects`. All seven documentation notebooks were repaired
  to use the qualified context and paclet links, and its name/context/Gaussian
  load-and-fit smoke test passes. Its Resource Definition Notebook is populated;
  official guide/category selection, Check -> All, repository build and preview
  remain pre-submission steps.

## Release decision

Independent Claude CLI verdict before correction: **CONDITIONAL PASS**, with
the clipped page-7 label as its sole publication blocker. The defect and a
minor evaluation-date mismatch were corrected. Final local audit verdict:
**PASS**.

GitHub verification after publication: repository visibility is **PUBLIC**,
`isPrivate` is false, the default branch is `main`, and local and remote both
resolve to commit `fc311ea6056300a1fe793fbe534982ff596221e6`. The final process
audit found no WolframScript, wolframscript, MathKernel, or zombie processes;
only the user's normal Wolfram Desktop kernel remained.
