# Paclet Repository submission record

## Update: version 1.2.5

Submitted on 2 December 2026.

- Repository name: `MarcoThiel/MMAMixedEffects`
- Version: `1.2.5`
- Submission ID: `6534`
- UUID: `e789641f-fcef-4c39-acbb-267bd933a08a`
- Submission result: `Success["ResourceSubmission", <|..., "DirectCreation" -> True,
  "Message" -> "Your paclet resource is being published"|>]`
- Source: GitHub `main` at `d720f3e`
- Public page:
  https://resources.wolframcloud.com/PacletRepository/resources/MarcoThiel/MMAMixedEffects/

### Exact 1.2.5 archive

- Official publisher-qualified build:
  `MarcoThiel__MMAMixedEffects-1.2.5.paclet`
- Persistent local copy:
  `outputs/MMAMixedEffects Paclet Repository Candidate 1.2.5/MarcoThiel/MMAMixedEffects/build/MarcoThiel__MMAMixedEffects-1.2.5.paclet`
- Size: 516924 bytes
- SHA-256 of the submitted archive:
  `0be492d29ae1901ba9968999fd2633365745499e25264545ed5f84d8beba45e9`
- Files in the archive: 30. Documentation notebooks: 7.
- The definition-notebook scrape re-creates the archive from the build
  directory every time it runs, so the zip hash differs between scrapes of
  identical content. The submission script therefore compared the scraped
  archive file by file (SHA-256 of each of the 30 files) with the unpacked
  tree that had been tested, and submitted only on an exact match.

### Update validation

- The complete native suite passed: 342 succeeded, 0 failed.
- Documentation build: 126 example inputs evaluated on six pages, 0 problems.
  The built pages were re-evaluated in a fresh kernel both in the source tree
  and in the publisher-qualified candidate: 126 Input cells, 106 Output
  cells, 12 shown messages, 0 problems in each.
- Namespace conversion, converted-documentation check, candidate smoke test,
  and all eight repository example Input cells passed.
- Official definition-notebook check: one `PacletFilesChanged` suggestion and
  nothing else. Build: success, 7 documentation notebooks. Scrape: a
  `ResourceObject` with no hints.
- The unpacked archive passed the candidate smoke test and the sequence of
  adaptive-quadrature nonlinear fits that terminated the kernel before 1.2.5.
- The archive scan found no credentials, email addresses, private keys, or
  local paths.
- Keywords: the scrape now returns all twelve. Earlier submissions carried
  only the last one, because the keyword cells had no `CellID`.

### State after submission

- The resource system reported version 1.2.5 as current, with all versions
  `1.2.1, 1.2.2, 1.2.4, 1.2.5`, within a minute of the submission.
- About ten minutes later the paclet-site index (`PacletFindRemote` with
  `UpdatePacletSites -> True`) listed `1.2.5, 1.2.4, 1.2.2, 1.2.1`.
- The public web page still showed 1.2.4 when last fetched (the fetch may have
  been served from a cache). A public install of 1.2.5 in a fresh kernel has
  not yet been performed.

### Submission client

The 15.0.1 workaround described at the end of this file was used again:
`System`$PublisherID` scoped to the slug `MarcoThiel` for the short-name
validator, with the internal Publisher ID `marcothiel` passed to
`ResourceSubmit`, and `"Version" -> "1.2.5"`.

## Validated update: version 1.2.4

Submitted and published on 7 August 2026.

- Repository name: `MarcoThiel/MMAMixedEffects`
- Version: `1.2.4`
- Submission ID: `0643`
- UUID: `e789641f-fcef-4c39-acbb-267bd933a08a`
- Submission result: `Success["ResourceSubmission", ...]`
- Publisher portal status: `Published`
- Public page:
  https://resources.wolframcloud.com/PacletRepository/resources/MarcoThiel/MMAMixedEffects/

### Exact 1.2.4 archive

- Official publisher-qualified build:
  `MarcoThiel__MMAMixedEffects-1.2.4.paclet`
- Persistent local copy:
  `outputs/MMAMixedEffects Paclet Repository Candidate 1.2.4 Clean/MarcoThiel/MMAMixedEffects/build/MarcoThiel__MMAMixedEffects-1.2.4.paclet`
- Size: 432961 bytes
- SHA-256:
  `2c193f2fcfb29a75caeaf3fe0656cffe254c1b6d29c70a509bd6834d81c9e25a`
- Files in the official local build: 30
- Documentation notebooks: 7
- Installed public server build location ended in:
  `Paclets/Repository/MarcoThiel__MMAMixedEffects-1.2.4`

### Update validation

- The complete native suite passed: 295 succeeded, 0 failed.
- Explicit original-functionality spot checks passed: 96 succeeded, 0 failed.
- Two live model comparisons and four small-sample-inference comparisons
  passed against R `lme4`, `lmerTest`, `pbkrtest`, and Python `statsmodels`.
- All eight repository example Input cells evaluated; all six stored
  output-bearing cells matched, without messages or held fit calls.
- The official submission scrape returned a `ResourceObject` with no hints.
- All seven documentation notebooks built successfully; none failed.
- The archive scan found no credentials, email addresses, Dropbox links,
  private keys, or private local paths.
- The public page displays the explicit **What's new in version 1.2.4** section
  and the automatic **Version History**, including 1.2.4 dated 7 August 2026.
- `PacletFindRemote[..., UpdatePacletSites -> True]` returned 1.2.4, and a
  forced public install loaded version 1.2.4 in a fresh kernel.
- Fresh public-install smoke tests passed for the public name and context and
  for Gaussian, generalized, and nonlinear fitting.

An initially stale local `ResourceObject` cache still reported 1.2.2. The live
web page, publisher portal, refreshed remote paclet index, installed public
version, and fresh-kernel smoke tests independently confirm 1.2.4.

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
