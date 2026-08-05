# Paclet Repository submission record

## Corrective update: version 1.2.2

Submitted and published on 5 August 2026.

- Repository name: `MarcoThiel/MMAMixedEffects`
- Version: `1.2.2`
- Submission ID: `6922`
- UUID: `e789641f-fcef-4c39-acbb-267bd933a08a`
- Submission result: `Success["ResourceSubmission", ...]`
- Live resource API version after publication: `1.2.2`
- Public page:
  https://resources.wolframcloud.com/PacletRepository/resources/MarcoThiel/MMAMixedEffects/

### Exact 1.2.2 archives

- Local submitted build: `MarcoThiel__MMAMixedEffects-1.2.2.paclet`
- Size: 429861 bytes
- Local SHA-256:
  `044ba48615db1aa4302f86d90dddaddb210e1f9fe1c2823bde7a77b03fa1aa64`
- Public server copy downloaded after publication: 429861 bytes
- Public server SHA-256:
  `35ffb3c9b4a41b23bb758f4154200d59055e68379edbb484016dd7557027c598`
- Files in archive: 30
- Documentation notebooks: 7

The server copy is repackaged and therefore has a different ZIP hash from the
local build. Its extracted contents passed the repository candidate smoke test.

### Corrective validation

- The publisher-qualified candidate contains the context-mapped loader
  `Kernel/MMAMixedEffects.wl`; `Needs["MarcoThiel`MMAMixedEffects`"]` succeeds.
- Gaussian, generalized, and nonlinear candidate smoke tests passed before
  submission and again against the downloaded public server archive.
- All eight resource-page Input cells evaluated; all seven stored Output cells
  matched at their displayed precision, with no held examples or messages.
- The complete source suite passed: 275 succeeded, 0 failed.
- All seven documentation notebooks built successfully; none were skipped.
- QuickStart, built-paclet smoke, documentation structure, dead-link, secret,
  credential, email-address, and local-path checks passed.
- The official submission scrape returned a `ResourceObject` with no hints.

Version 1.2.2 corrects the 1.2.1 context-loading failure, inert and
non-self-contained repository examples, dead documentation links, and the
QuickStart property typo. Existing 1.2.1 installations should be uninstalled
and reinstalled to obtain 1.2.2.

Submission completed on 5 August 2026.

## Published resource

- Repository name: `MarcoThiel/MMAMixedEffects`
- Version: `1.2.1`
- Submission ID: `9110`
- Submission result: `Success["ResourceSubmission", ...]`
- Portal status: `Published`
- Public page:
  https://resources.wolframcloud.com/PacletRepository/resources/MarcoThiel/MMAMixedEffects/

## Exact archive

- File: `MarcoThiel__MMAMixedEffects-1.2.1.paclet`
- Size: 432110 bytes
- SHA-256:
  `adb6e3f4456ddf2138f7039b68f4093d65e54847a28b4e4e5b9dcf8e8b8ffcc6`
- Files in archive: 29
- Documentation notebooks: 7

## Final validation

- Official definition-notebook `Check -> All`: no errors; the only record was
  the expected first-version suggestion for retaining 1.2.1 instead of 1.0.0.
- Repository documentation conversion: 7 notebooks inspected, no unqualified
  context, categorization metadata, URI, paclet tag, paclet object lookup, or
  link remained.
- Public symbols declared in the Kernel extension: 6.
- Exact unpacked archive smoke test:
  `Name`, `Context`, `GaussianFit`, `GeneralizedFit`, and `NonlinearFit` all
  returned `True`.
- Secret/path scan: no credentials, private keys, email addresses, or local
  absolute paths in the 29 submitted files.
- Public page verification: installation and loading instructions, guide, six
  symbol pages, version 1.2.1, MIT licence, and GitHub source link present.

## Wolfram 15.0.1 submission-client workaround

The local submission client initially placed the unevaluated private symbol
``ResourceSystemClient`Private`validateShortName`` in the request. The server
correctly rejected that request as containing a disallowed symbol. The account
uses internal Publisher ID `marcothiel` and Repository slug `MarcoThiel`; with
``System`$PublisherID`` unset, the client did not reduce its short-name validator.

The successful submission scoped ``System`$PublisherID`` to the Repository slug
for local validation while explicitly supplying the real internal Publisher ID
to `ResourceSubmit`. This affected only the submission-client validation
context; it did not change the paclet, archive, namespace, or public metadata.
