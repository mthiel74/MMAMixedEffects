# Claude brutal-critic review

Run locally with Claude Code 2.1.220 on 2 August 2026. The first two broad runs exhausted their budgets without returning a report; the final compact, direct, safe-mode run completed successfully and made no edits.

## Scores returned by Claude

| Dimension | Score |
|---|---:|
| Scientific reliability | 64/100 |
| API maturity | 68/100 |
| Documentation quality | 76/100 |
| Community-post readiness | 52/100 |

## Prioritized findings

1. **High — Community code cells were constructed from strings.** `Community/BuildCommunityPost.wls` used `Cell[string,"Input"]`; Claude challenged whether the shown cells are genuinely executable and whether the hard-coded patient results are derived from the exact displayed data. Fix: construct real `BoxData` input cells and add a numerical consistency gate.
2. **Medium — the style-fidelity claim was too broad.** The supplied `125916155.nb` has a flat numbered-section narrative and different end matter. Earlier user instructions explicitly requested no “How to cite” section, so the fix is to describe the reference as a visual/style source, not claim structural identity.
3. **High — Gaussian residual scale is optimized rather than analytically concentrated.** This can cost evaluations compared with lme4/nlme. Fix only after reference tests and timing show that profiling preserves all weighted/residual-structure likelihood conventions.
4. **High — the global “never dense n by n” claim needs qualification.** A single large residual-correlation group forms a dense block. Fix: state the block-size condition, add a large-single-block diagnostic, and pursue structured AR(1)/Toeplitz solvers separately.
5. **Medium — theta ordering was called lme4-compatible without a direct round-trip test.** Fix: either match lme4 storage order or document MMAMixedEffects ordering precisely and test a known two-dimensional factor.
6. **High — relaxed conditional-mode convergence should remain visible.** A result that meets only a looser fallback tolerance should not be indistinguishable from one meeting the requested tolerance. Fix: add an explicit diagnostic state and regression test.
7. **Medium — AGHQ can exceed the tensor budget for connected crossed effects.** Fix: document that `MaxQuadraturePoints` may reject high-dimensional connected components; never silently relabel a Laplace fallback as AGHQ.
8. **Medium — advanced-family dispersion hooks should fail loudly if load order is broken.** Fix: replace silent default behavior with a targeted failure and standalone-engine test.
9. **Medium — unresolved nonlinear symbols should be reported immediately.** Fix: surface the exact typo from `nleCompileModel` and test the message.
10. **Medium — non-smooth nonlinear expressions need explicit handling.** Fix: detect or warn about `Abs`, `Max`, and `Piecewise` near derivative-based fitting.
11. **Medium — safe Cholesky symmetrization should check the discarded antisymmetric component.** Fix: tolerate floating-point noise but fail on material asymmetry.
12. **Low — fitted-object assembly is duplicated across the three public fitters.** Fix: share diagnostics/model-assembly helpers after numerical behavior is frozen by regression tests.
13. **High — validation totals must be reproducible, not merely stated.** Fix: attach raw clean-kernel Wolfram, R, and Python logs and regenerate comparison CSVs in the release workflow.
14. **Medium — the documentation style audit is self-authored evidence.** Fix: retain the official `PacletDocumentationBuild` output and add an independent rendered-page comparison against installed Wolfram pages.
15. **Medium — the Community post should use the reference notebook’s pacing more closely.** Fix: flatter numbered sections, hero-first opening, equations integrated into a case narrative, and fewer taxonomy-style subsections.

## Claude’s recommended seven-beat story

1. Cold open: Maya has a decision to make from 144 rows.
2. Trap: the independent-row fit looks decisive.
3. Reveal: there are only 24 experimental units.
4. Idea: one equation and one picture explain partial pooling.
5. Generalization: clinics/raters, events/counts, then nonlinear trajectories.
6. Reckoning: “why should you believe this?” answered by independent validation.
7. Close: Maya gives the second, more defensible briefing and the reader gets a five-line starting point.

## Evidence Claude requested before the word “reliable”

- Re-run the complete native suite in a clean kernel and retain the raw log.
- Re-run R and Python reference suites and regenerate all comparisons.
- Round-trip covariance-factor ordering against lme4.
- Test one large, single residual-correlation block.
- Test a crossed GLMM requested under AGHQ and verify the documented failure/fallback behavior.
- Test advanced-family load-order failure behavior.
- Evaluate the exact Community-post patient example and compare every displayed number.
- Visually compare rendered official help pages and the Community PDF with real Wolfram reference artifacts.

Claude explicitly stated that its review was static: it did not execute Wolfram, R, or Python, did not install the paclet, and did not visually inspect rendered PDFs. Those checks remain the release workflow’s responsibility.
