pnAncestors = DeleteDuplicates@FixedPointList[DirectoryName, ExpandFileName[Directory[]]];
pnRoots = DeleteDuplicates@Flatten[
  ({#, FileNameJoin[{#, "work", "MMA MixedEffects"}],
      FileNameJoin[{#, "MMA MixedEffects"}]} &) /@ pnAncestors];
pnRoot = SelectFirst[pnRoots,
  FileExistsQ[FileNameJoin[{#, "Kernel", "PublicAPI.wl"}]] &, $Failed];
If[pnRoot === $Failed, Print["PublicNonlinearTests: package root not found"]; Abort[]];
Get[FileNameJoin[{pnRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[t, site, subject, asym, rate];

siteShift = <|1 -> -4., 2 -> 5.|>;
subjectShift = <|{1, 1} -> -2., {1, 2} -> 1.5,
  {2, 1} -> -1., {2, 2} -> 2.|>;
nonlinearData = Flatten[Table[
  {N[age], s, id, N[(105. + siteShift[s] + subjectShift[{s, id}])
      (1. - Exp[-.38 age]) + .1 age + .08 Sin[age + s + id]]},
  {s, 2}, {id, 2}, {age, {1., 2., 4., 6.}}], 2];
nonlinearData = ReplacePart[nonlinearData, {5, 1} -> Missing["NA"]];

nonlinearFit = NonlinearMixedEffectsModelFit[
  nonlinearData, asym (1. - Exp[-rate t]),
  {asym -> 100., rate -> .32},
  {{{asym}, site}, {{asym}, NestedGrouping[site, subject]}},
  {t, site, subject}, Method -> "ML", LikelihoodApproximation -> "Laplace",
  MissingDataMethod -> "Exclude", Weights -> Table[1. + .02 i,
    {i, Length[nonlinearData]}], LinearOffsetFunction -> .1 t,
  ResidualCorrelation -> <|"Type" -> "AR1", "Phi" -> .15|>,
  ResidualGrouping -> NestedGrouping[site, subject], ResidualCovariate -> t,
  VarianceFunction -> <|"Type" -> "Power", "Power" -> .05|>,
  VarianceCovariate -> t, OptimizationStarts -> 1, MaxIterations -> 140,
  InnerMaxIterations -> 90, ConvergenceTolerance -> 10.^-5,
  QuadratureOrder -> 5];

VerificationTest[Head[nonlinearFit], MixedEffectsModel,
  TestID -> "public-nonlinear-object"]
VerificationTest[nonlinearFit["ModelType"], "NonlinearMixedModel",
  TestID -> "public-nonlinear-model-type"]
VerificationTest[nonlinearFit["LikelihoodApproximation"], "Laplace",
  TestID -> "public-nonlinear-laplace-method"]
VerificationTest[nonlinearFit["ExcludedRowIndices"], {5},
  TestID -> "public-nonlinear-missing-audit"]
VerificationTest[Length[nonlinearFit["GroupingVariables"]], 2,
  TestID -> "public-nonlinear-nested-factors"]
VerificationTest[AssociationQ[nonlinearFit["RandomEffects"]] &&
    Length[nonlinearFit["RandomEffectCovarianceMatrices"]] == 2,
  True, TestID -> "public-nonlinear-random-properties"]
VerificationTest[Head[nonlinearFit["RandomEffectsDesignMatrix"]], SparseArray,
  TestID -> "public-nonlinear-sparse-derivative-design"]
VerificationTest[Dimensions[nonlinearFit["FixedEffectCovariance"]], {2, 2},
  TestID -> "public-nonlinear-fixed-covariance"]
VerificationTest[And @@ (Length[nonlinearFit[#]] == 15 & /@
    {"PopulationPredictedResponse", "ConditionalPredictedResponse",
     "MarginalPredictedResponse", "Residuals", "PearsonResiduals"}),
  True, TestID -> "public-nonlinear-fitted-vectors"]
VerificationTest[NumericQ[nonlinearFit[3., 1, 1]], True,
  TestID -> "public-nonlinear-known-group-prediction"]
VerificationTest[
  nonlinearFit[<|t -> 3., site -> 99, subject -> 99|>,
    NewGroupAction -> "Population"],
  nonlinearFit[<|t -> 3., site -> 99, subject -> 99|>,
    IncludeRandomEffects -> False],
  SameTest -> (Abs[#1 - #2] < 10^-10 &),
  TestID -> "public-nonlinear-new-group-population"]
VerificationTest[Keys[nonlinearFit[{"AIC", "BIC", "ConvergenceReport"}]],
  {"AIC", "BIC", "ConvergenceReport"},
  TestID -> "public-nonlinear-property-list"]
VerificationTest[BooleanQ[nonlinearFit["Converged"]] &&
    AssociationQ[nonlinearFit["ConvergenceReport"]], True,
  TestID -> "public-nonlinear-convergence-diagnostic"]
VerificationTest[Abs[nonlinearFit["FixedEffects"]["rate"] - .38] < .08,
  True, TestID -> "public-nonlinear-rate-recovery"]

(* A scalar latent component exercises the public adaptive-quadrature path. *)
aghqData = Table[{N[age], "one", N[80. (1. - Exp[-0.45 age]) + 0.05 Cos[age]]}, {age, {1., 2., 3., 5., 7.}}];
aghqFit = NonlinearMixedEffectsModelFit[aghqData,
  asym (1. - Exp[-rate t]), {asym -> 75., rate -> .4}, {{asym}, subject},
  {t, subject}, Method -> "AGHQ", QuadratureOrder -> 5,
  OptimizationStarts -> 1, MaxIterations -> 90, InnerMaxIterations -> 70,
  ConvergenceTolerance -> 10.^-5];

VerificationTest[Head[aghqFit], MixedEffectsModel,
  TestID -> "public-nonlinear-aghq-object"]
VerificationTest[aghqFit["LikelihoodApproximation"], "AdaptiveGaussHermite",
  TestID -> "public-nonlinear-aghq-method"]
VerificationTest[NumericQ[aghqFit[3., "one"]], True,
  TestID -> "public-nonlinear-aghq-prediction"]

VerificationTest[
  Quiet[NonlinearMixedEffectsModelFit[aghqData,
    asym (1. - Exp[-rate t]), {asym -> 75., rate -> .4}, {{asym}, subject},
    {t, subject}, "NotAnOption" -> 1]], $Failed,
  TestID -> "public-nonlinear-rejects-unknown-option"]

VerificationTest[
  Quiet[NonlinearMixedEffectsModelFit[aghqData,
    asym (1. - Exp[-raet t]), {asym -> 75., rate -> .4}, {{asym}, subject},
    {t, subject}, OptimizationStarts -> 1, MaxIterations -> 10]],
  $Failed, TestID -> "public-nonlinear-rejects-and-identifies-unresolved-symbol"]
