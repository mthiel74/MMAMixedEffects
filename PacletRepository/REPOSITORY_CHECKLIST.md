# Repository readiness checklist

Official guidance checked on 4 August 2026.

## Version 1.2.5 update (2 December 2026)

- [x] Pass the 342-test native gate.
- [x] Build the six reference pages from evaluated examples (126 inputs) and
  re-evaluate them in a fresh kernel, in the source tree and in the
  publisher-qualified candidate.
- [x] Rebuild and re-check the demonstration notebook.
- [x] Evaluate all eight repository example Input cells.
- [x] Convert to the publisher-qualified namespace and pass the candidate
  smoke tests on the source copy and on the unpacked archive.
- [x] Official check (one `PacletFilesChanged` suggestion), build of all seven
  documentation notebooks, and scrape with no hints and all twelve keywords.
- [x] Scan the 30-file archive for credentials and private paths.
- [x] Submit as submission **6534**; the resource system reports 1.2.5 as the
  current version.
- [ ] Confirm the public page's update section and version history once the
  page has refreshed.
- [ ] Force-refresh the public paclet index, install 1.2.5, and run the
  fresh-kernel smoke test.
- [ ] Re-run the live R and Python reference comparisons (not repeated for
  this release).

## Version 1.2.4 update (7 August 2026)

- [x] Add the treatment-by-time IID example and explicit **What's new in
  version 1.2.4** web-page section.
- [x] Pass the 295-test native gate and 96-test original-functionality spot
  check.
- [x] Pass two model and four inference comparisons against R and Python.
- [x] Evaluate all eight repository example Input cells and compare all six
  stored output-bearing cells.
- [x] Convert to the publisher-qualified namespace and pass fresh Gaussian,
  generalized, and nonlinear candidate smoke tests.
- [x] Build all seven documentation notebooks with the official builder.
- [x] Scan the exact 30-file archive for credentials and private paths.
- [x] Submit as submission **0643** and confirm portal status `Published`.
- [x] Confirm the public page's update section and automatic version history.
- [x] Force-refresh the public paclet index, install 1.2.4, and pass the
  fresh-kernel public-name, context, and three-engine smoke test.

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
- [x] Run the official submission scrape/check; it completed with no hints.
  The independent page-example gate also evaluated all eight Input cells.

## Namespace and semantic versioning

- [x] Required repository name confirmed by the official converter as
  `MarcoThiel/MMAMixedEffects`.
- [x] Required public context confirmed as `MarcoThiel`MMAMixedEffects``.
- [x] Version 1.2.1 was published broken: it could not be loaded
  with Needs (missing context-mapped Kernel/MMAMixedEffects.wl) and its page
  examples were inert (HoldForm-wrapped cells). Corrective version 1.2.2 is
  now published and the live resource API reports version 1.2.2.
- [x] Update kernel code, documentation links, definition-notebook examples,
  and notebook setup cells in the converted copy.
- [x] Run `FixConvertedDocumentation.wls`; the official converter correctly
  rewrites kernel contexts but leaves public-symbol declarations,
  documentation categorization metadata, URIs, paclet tags, paclet object
  lookups, and some links unchanged.
- [x] Confirm the signed-off 295-test source release, then run the
  publisher-qualified archive smoke test: paclet name, public context, and
  converged Gaussian, generalized, and nonlinear fits pass.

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
- [x] Perform the official local deployment and inspect its resource metadata,
  guide, examples, hero image, licence, and source link. A cloud preview is not
  required for Repository submission.
- [x] Run the final secret/path scan on the exact 30-file built archive; no
  credentials, private keys, email addresses, or local absolute paths found.
- [x] Obtain explicit author confirmation before submission.
- [x] Submit local archive SHA-256
  `044ba48615db1aa4302f86d90dddaddb210e1f9fe1c2823bde7a77b03fa1aa64`.
- [x] Record corrective submission ID `6922`; the live resource API reports
  `MarcoThiel/MMAMixedEffects` version 1.2.2.
- [x] Query the live resource metadata, download the public 1.2.2 server
  archive, and rerun the qualified-context and three-model smoke test.
