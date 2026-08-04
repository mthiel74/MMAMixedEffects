You are a brutal independent reviewer. Read only the following local materials and return a concise report; do not delegate and do not edit files.

1. Community/BuildCommunityPost.wls
2. 125916155.nb (local review input, not redistributed; use text/stylesheet inspection only)
3. Documentation/BuildDocumentation.wls
4. Documentation/DOCUMENTATION_STYLE_AUDIT.md
5. PacletInfo.wl, Kernel/PublicAPI.wl, Kernel/GaussianEngine.wl, Kernel/GeneralizedEngine.wl, Kernel/NonlinearEngine.wl
6. VALIDATION.md and Tests/RunAllTests.wls

Judge scientific correctness and overclaims, Wolfram-language/API idiom, official documentation-page parity, validation credibility, and whether the Community post has the visual style and narrative quality of the supplied reference.

Return exactly:

- Four 0-100 scores: scientific reliability, API maturity, documentation quality, Community-post readiness.
- The 15 most important findings, ordered by severity. Each must cite a file and exact symbol/section, explain impact, and propose one concrete fix plus validation.
- A seven-beat story outline for the Community post.
- A short checklist titled “Evidence needed before saying reliable.”
- Anything you could not verify.

Be specific and skeptical. Do not spend time reading generated binary notebooks or the paclet archive; judge those through their source/build files.
