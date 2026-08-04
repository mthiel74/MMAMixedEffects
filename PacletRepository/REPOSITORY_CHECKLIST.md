# Repository readiness checklist

Official guidance checked on 4 August 2026.

## Definition notebook

- [x] Official blank Paclet Resource Definition Notebook retained.
- [x] Existing paclet source and built documentation are available.
- [x] Proposed web metadata and examples are drafted.
- [x] Convert a copy with Publisher Slug `MarcoThiel`.
- [x] Save the generated notebook as `ResourceDefinition.nb` beside the
  converted `PacletInfo.wl`.
- [x] Populate the headline image, Web Content, concise Examples, authorship,
  source URL, keywords, compatibility, disclosures, and author notes.
- [x] Select the main guide and repository categories in the converter-owned
  chooser controls.
- [x] Run **Check -> All** and resolve every error and applicable suggestion.
  The sole remaining item is the Repository's non-blocking suggestion that a
  new resource would typically start at 1.0.0; 1.2.1 is intentionally retained
  to match the tested public project release.

## Namespace and semantic versioning

- [x] Required repository name confirmed by the official converter as
  `MarcoThiel/MMAMixedEffects`.
- [x] Required public context confirmed as `MarcoThiel`MMAMixedEffects``.
- [x] This is the first release of a distinct publisher-qualified resource;
  the official converter retains the tested version 1.2.1.
- [x] Update kernel code, documentation links, definition-notebook examples,
  and notebook setup cells in the converted copy.
- [x] Run `FixConvertedDocumentation.wls`; the official converter correctly
  rewrites kernel contexts but leaves some built documentation contexts and
  paclet links unchanged.
- [x] Run the publisher-qualified candidate smoke test: paclet name, context,
  and converged Gaussian fit pass.
- [ ] Re-run the complete numerical and presentation gates against a
  repository build after the definition notebook passes its official checks.

## Documentation

- [x] Main guide page exists.
- [x] Six symbol pages use Wolfram-style Usage, Details and Options sections.
- [x] Comprehensive examples live in installed documentation rather than the
  web-definition notebook.
- [x] Confirm all seven built documentation notebooks use the qualified
  context and qualified paclet links; no unqualified references remain.
- [x] Run repository definition-notebook documentation validators.

## Licence, data and disclosures

- [x] MIT project licence included.
- [x] GPL-2, GPL-3 and AGPL-3 upstream licence texts included.
- [x] Every redistributed validation dataset is mapped to package, version and
  licence in `THIRD_PARTY_DATA.md`.
- [x] Maya clinical story and patient data are explicitly fictional and
  synthetic.
- [x] Optional external R/Python validation is disclosed.
- [x] Bundled-file imports and temporary notebook progress UI are disclosed.
- [x] No fitting-time API, cloud-account, external-service or parallel-kernel
  dependency.

## Release and publication

- [x] Build the converted paclet from the definition notebook; all seven
  documentation notebooks built successfully.
- [x] Load the built output in a clean Wolfram session and run Gaussian,
  generalized, and nonlinear smoke tests.
- [ ] Perform a personal cloud deployment and inspect the generated web page.
  The 4 August 2026 CloudPreview upload returned `ConfirmationFailed`; a
  follow-up account query found no matching private cloud object.
- [ ] Run the final secret/path scan on exactly the files to be submitted.
- [ ] Obtain explicit author confirmation immediately before clicking
  **Submit to Repository**.
