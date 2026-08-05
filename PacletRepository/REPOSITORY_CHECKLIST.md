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
- [ ] Run **Check -> All** and resolve every error and applicable suggestion.
  (Redo for the 1.2.2 resubmission; the 1.2.1 pass is void.)

## Namespace and semantic versioning

- [x] Required repository name confirmed by the official converter as
  `MarcoThiel/MMAMixedEffects`.
- [x] Required public context confirmed as `MarcoThiel`MMAMixedEffects``.
- [ ] Version 1.2.1 is LIVE on the repository and BROKEN: it cannot be loaded
  with Needs (missing context-mapped Kernel/MMAMixedEffects.wl) and its page
  examples are inert (HoldForm-wrapped cells). This submission is the 1.2.2
  fix release; confirm the converter carries version 1.2.2 from PacletInfo.wl.
- [x] Update kernel code, documentation links, definition-notebook examples,
  and notebook setup cells in the converted copy.
- [x] Run `FixConvertedDocumentation.wls`; the official converter correctly
  rewrites kernel contexts but leaves public-symbol declarations,
  documentation categorization metadata, URIs, paclet tags, paclet object
  lookups, and some links unchanged.
- [x] Confirm the signed-off 275-test source release, then run the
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
- [x] Run the final secret/path scan on the exact 29-file built archive; no
  credentials, private keys, email addresses, or local absolute paths found.
- [x] Obtain explicit author confirmation before submission.
- [x] Submit archive SHA-256
  `adb6e3f4456ddf2138f7039b68f4093d65e54847a28b4e4e5b9dcf8e8b8ffcc6`.
- [x] Record submission ID `9110` and verify the publisher portal reports
  `MarcoThiel/MMAMixedEffects` version 1.2.1 as **Published**.
- [x] Open the public resource page and verify installation instructions, the
  guide, all six symbol pages, version, licence, and source link.
