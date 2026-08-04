# Wolfram Language Paclet Repository submission

This directory contains the submission dossier for MMAMixedEffects. It does
not replace the signed-off 1.2.1 source tree and it does not submit anything
automatically.

## Publisher identity and repository namespace

Account Publisher ID: `marcothiel`

Repository Publisher Slug: `MarcoThiel`

Repository paclet name: `MarcoThiel/MMAMixedEffects`

Repository context: `MarcoThiel`MMAMixedEffects``

The Wolfram Language Paclet Repository converter uses the Publisher Slug to
prefix the paclet name and every public context. The signed-off source uses the
context `MMAMixedEffects``. The converted repository paclet is a distinct,
publisher-qualified resource rather than an in-place update of that name, so
the official converter retains version **1.2.1** for this first repository
submission. The original source remains intact.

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
- `FixConvertedDocumentation.wls` repairs documentation contexts and paclet
  links that the official converter leaves at the unqualified source name.
- `SmokeRepositoryCandidate.wls` verifies the publisher-qualified name,
  public context, and a converged Gaussian fit.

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
7. Run the full 275-test gate, external-reference validation, documentation
   checks, neutral-path build, built-paclet smoke suite, secret scan, and PDF
   visual QA again. A namespace conversion is not accepted on the strength of
   mechanical replacement alone.
8. In the definition notebook run **Check -> All**, resolve every error, then
   **Build** and perform a personal deployment for preview.
9. Inspect the deployed web page and installed documentation.
10. Only then use **Submit to Repository**. That final submission is an
    external publication action and requires explicit confirmation at the
    moment it is performed.

## Account handoff

The signed-in publisher page was verified on 4 August 2026: account Publisher
ID `marcothiel`, Publisher Slug `MarcoThiel`, display name Marco Thiel. No
pending submission existed at the time of inspection.

The converted candidate currently passes documentation-namespace repair and
the publisher-qualified load-and-fit smoke test. Its official definition
notebook is populated, but the main-guide/category selectors, **Check -> All**,
repository build, personal preview, and final submission remain deliberately
unperformed.
