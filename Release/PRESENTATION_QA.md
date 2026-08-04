# MMAMixedEffects 1.2.1 presentation QA

Verified on 4 August 2026.

- Community notebook: 61 stored graphics, 25 stored outputs, all 20 content
  checks passed.
- Demo notebook: version 1.2.1, 15 feature examples, 42 validation examples,
  34 input cells, 29 output cells, and 81 stored graphics boxes.
- Documentation: six symbol pages passed the required-style and forbidden-style
  audit; the guide and all pages were rebuilt into the paclet.
- Paclet smoke: 1.2.1 loaded from the built release and returned valid
  Gaussian, generalized, and nonlinear fitted objects and predictions.
- PDF inspection: nine PDFs, 48 pages, zero blank-page flags.
- Extracted-text scan: no `$Failed`, evaluation messages, missing-key failures,
  stale release labels, character corruption, or literal `[CapitalLambda]`,
  `[Theta]`, `[Beta]`, or `[Epsilon]` placeholders.
- Full-resolution visual checks confirmed properly typeset Greek mathematics,
  readable axis/tick labels, a labelled five-layer section 9 validation
  scorecard, and an unclipped numerical-architecture diagram.
- Community-post plot typography was rechecked across all 19 rendered pages at
  full resolution: axis labels use 18-point type, tick labels use 15-point
  type, wide legends sit below their plots, and explicit major ticks remain
  correctly positioned without clipping.
- Community-post tables use 10-point type for dense comparisons and 11-12
  point type for overview/audit tables; the decision table starts on a clean
  page. The nested-versus-crossed diagram was corrected after an independent
  review found its right-hand label too close to the plot boundary.
- The final Community notebook was exported as one continuous 19-page A4 PDF
  in 9 seconds using a temporary print copy that replaces only the embedded
  animation raster with its identical PNG preview. The evaluated `.nb` remains
  self-contained and animated. A 144-DPI contact sheet plus full-resolution
  checks of pages 2, 7, 12-17 confirmed coherent story transitions, the
  unclipped `items` label, readable plot typography and tables, correctly
  typeset Greek mathematics, and no blank or message-filled output.

No numerical kernel source changed between 1.2.0 and 1.2.1. The previously
completed 275/275 native test gate and external-reference validation therefore
remain the numerical release evidence; 1.2.1 is a presentation/documentation
patch.
