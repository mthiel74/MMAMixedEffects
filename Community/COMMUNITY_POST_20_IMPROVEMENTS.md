# Community post: 20 implemented improvements

This audit compares the previous post with the author's strongest recent Wolfram Community notebooks: a visual result first, a clear scientific question, equations before implementation detail, copyable code, progressive depth, honest validation, and a reproducible ending.

1. **Sharper hero promise.** The title and cover now state the concrete tension: the same measurements can lead to a different treatment decision when dependence is modelled correctly.
2. **Author and release context.** A compact byline identifies Marco Thiel, the 1.2 release, and the evaluation date without crowding the opening.
3. **Thirty-second map.** A visual reading guide tells readers where the patient example, syntax, model zoo, numerical details, and validation appear.
4. **Audience and prerequisites.** A short callout explains that the post is for users of `LinearModelFit`, `GeneralizedLinearModelFit`, repeated measures, and hierarchical data; R and Python are not required.
5. **Decision table, not prose alone.** The patient section now displays estimate, standard error, p-value, and scientific decision for both analyses.
6. **Partial-pooling figure.** A shrinkage plot shows raw patient means moving to conditional fitted means, making the central statistical mechanism visible.
7. **Partial-pooling equation.** The post introduces the weighted compromise between a group estimate and the population estimate, with an explanation of what controls the weight.
8. **R-to-Wolfram syntax bridge.** A side-by-side table maps fixed effects, correlated slopes, independent blocks, crossed factors, nesting, and offsets from formula notation to ordinary Wolfram expressions.
9. **Random-structure grammar.** A compact table distinguishes correlated, independent, crossed, and nested specifications and states the covariance implied by each.
10. **Nested-versus-crossed diagram.** A hierarchy/bipartite visual lets readers recognize their design before reading code.
11. **Residual-science visual.** Correlation decay and a fitted power variance function are plotted together, showing why residual structure is not a cosmetic option.
12. **Missing-data audit result.** The post displays `IncludedRowIndices` and `ExcludedRowIndices`, demonstrating that exclusion is explicit and reviewable.
13. **Three prediction targets.** A probability plot contrasts population, conditional, and marginal predictions and explains why they differ under nonlinear links.
14. **Family mean-variance gallery.** Poisson, NB2, and Gamma variance curves connect family selection to observable dispersion rather than presenting a name list.
15. **Nonlinear growth result.** The Orange data and fitted population logistic curve make the nonlinear engine visually concrete.
16. **Small-sample inference evidence.** A table compares Wolfram Satterthwaite/Kenward-Roger quantities with independent reference values, including differences and pass status.
17. **Progress and efficiency evidence.** The post shows the native progress panel and the four-case before/after benchmark instead of merely claiming that long fits are faster.
18. **Twenty-three-configuration core model zoo.** Gaussian, generalized, nonlinear, residual, and inference examples are summarized as one validation map with current pass status.
19. **Numerical architecture diagram.** A Wolfram-generated flow graphic connects expressions, sparse design matrices, conditional modes, likelihood integration, inference, and the fitted object.
20. **Stronger reproducible finish.** The conclusion now gives a five-line first fit, a precise artifact checklist, a diagnostic checklist, and an invitation to try a reader's own clustered dataset; no citation section is added.

All twenty items are represented in `BuildCommunityPost.wls` and checked by `CheckCommunityImprovements.wls` before release.
