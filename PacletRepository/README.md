# Wolfram Language Paclet Repository submission

This directory contains the submission dossier for MMAMixedEffects. It does
not replace the signed-off source tree and it does not submit anything
automatically.

## Publisher identity and repository namespace

Account Publisher ID: `marcothiel`

Repository Publisher Slug: `MarcoThiel`

Repository paclet name: `MarcoThiel/MMAMixedEffects`

Repository context: `MarcoThiel`MMAMixedEffects``

The Wolfram Language Paclet Repository converter uses the Publisher Slug to
prefix the paclet name and every public context. The signed-off source uses the
context `MMAMixedEffects``.

**Status (5 August 2026): corrective version 1.2.2 is published.** Version
1.2.1 installed but `Needs["MarcoThiel`MMAMixedEffects`"]` failed
(`Get::noopen`) because no context-mapped `Kernel/MMAMixedEffects.wl` existed,
and every example cell on the resource page is inert (`HoldForm`-wrapped by an
earlier version of `PopulateResourceDefinition.wls`). Version **1.2.2** fixes
both defects and was published as submission **6922**. The public server archive
was downloaded after publication and passed clean `Needs`, Gaussian,
generalized, and nonlinear smoke tests. The original source remains intact.

**Submitted update (2 December 2026): version 1.2.5**, submission **6534**.
The resource system reported 1.2.5 as the current version directly after the
submission and the paclet-site index listed it ten minutes later; the public
page had not yet refreshed. See
`SUBMISSION_RECORD.md` for the archive, the validation evidence, and the two
confirmation steps that remain open.

**Published update (7 August 2026): version 1.2.4 is live.** It contains the
adversarially reviewed treatment-by-time IID example, 295 passing tests,
expanded R/Python and small-sample validation, and rebuilt documentation. The
official build completed all seven documentation pages, the submission scrape
returned no hints, and the update was published as submission **0643**. The
public page contains an explicit **What's new in version 1.2.4** example section
as well as Wolfram's automatic **Version History**. A forced site refresh,
public installation, fresh `Needs`, and Gaussian, generalized, and nonlinear
smoke tests all passed against the server-published 1.2.4 paclet.

## Prepared material

- `SubmissionMetadata.wl` contains proposed web copy, keywords, categories,
  disclosures, source links, and a compact example plan.
- `REPOSITORY_CHECKLIST.md` maps the official repository requirements to
  concrete evidence in this project.
- `Unnamed-Paclet.nb` is the official blank definition-notebook launcher
  supplied by the author.
- `STORY_PROVENANCE.md` records that the Maya narrative and patient data are
  original fictional material, and explains the Orange benchmark transition.
- `PopulateResourceDefinition.wls` fills the official converted definition
  notebook with the hero, landing-page copy, concise examples, authorship,
  source link, keywords, compatibility, disclosures, and provenance note.
- `FixConvertedDocumentation.wls` declares all six public symbols and repairs
  documentation contexts, categorization metadata, URIs, paclet tags, paclet
  object lookups, and links that the official converter leaves at the
  unqualified source name.
- `SmokeRepositoryCandidate.wls` verifies the publisher-qualified name,
  public context, and converged Gaussian, generalized, and nonlinear fits.
- `SUBMISSION_RECORD.md` records the exact submitted archive, validation
  evidence, submission identifier, client workaround, and public URL.

## Safe conversion workflow

1. Make a copy of the signed-off source directory.
2. Open `Unnamed-Paclet.nb` in Wolfram Desktop and select that copy.
3. When prompted, choose **Convert a copy of paclet**. The signed-in converter
   selects Publisher Slug `MarcoThiel`, leaving the original source intact.
4. Confirm the generated paclet name is `MarcoThiel/MMAMixedEffects` and its
   public context is `MarcoThiel`MMAMixedEffects``.
5. Run `PopulateResourceDefinition.wls` against the generated definition
   notebook and select the main guide and categories in the official chooser
   controls. Keep examples concise; comprehensive examples remain in the
   installed documentation.
6. Update all package, documentation, tests, demos, and Community-post `Needs`
   expressions to the prefixed context.
7. Run `SmokeResourceExamples.wls` against the populated definition notebook
   and the converted paclet copy; it evaluates every example Input cell the
   way a page visitor would and fails on messages, `$Failed`, inert
   `HoldForm` cells, or unevaluated fit calls.
8. Run the full native test gate, external-reference validation, documentation
   build and example re-evaluation checks, neutral-path build, built-paclet smoke suite, secret scan, and PDF
   visual QA again. A namespace conversion is not accepted on the strength of
   mechanical replacement alone.
9. In the definition notebook run **Check -> All**, resolve every error, then
   **Build** and perform a personal deployment for preview.
10. Inspect the deployed web page and installed documentation.
11. Only then use **Submit to Repository**. That final submission is an
    external publication action and requires explicit confirmation at the
    moment it is performed.

## Account handoff

The signed-in publisher page was verified on 4 August 2026: account Publisher
ID `marcothiel`, Publisher Slug `MarcoThiel`, display name Marco Thiel. No
pending submission existed at the time of inspection.

The 1.2.1 archive was submitted as submission **9110** on 5 August 2026 and
published as `MarcoThiel/MMAMixedEffects` version **1.2.1** (see
`SUBMISSION_RECORD.md` for the exact archive, validation evidence, and the
submission-client workaround). The live resource is:

https://resources.wolframcloud.com/PacletRepository/resources/MarcoThiel/MMAMixedEffects/

The 1.2.1 candidate verification is void. The corrective 1.2.2 release fixed
the namespace and example failures, and version 1.2.4 is now the current public
release. If a local paclet-site cache still selects an older version, use
`PacletInstall["MarcoThiel/MMAMixedEffects", UpdatePacletSites -> True]`.
The current public 1.2.4 installation passed fresh-kernel namespace and
Gaussian, generalized, and nonlinear smoke tests.
