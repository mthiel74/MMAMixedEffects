# Paclet Repository submission record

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
