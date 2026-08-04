paAncestors = DeleteDuplicates@FixedPointList[DirectoryName, ExpandFileName[Directory[]]];
paRoots = DeleteDuplicates@Flatten[({#, FileNameJoin[{#, "work", "MMA MixedEffects"}],
      FileNameJoin[{#, "MMA MixedEffects"}]} &) /@ paAncestors];
paRoot = SelectFirst[paRoots,
  FileExistsQ[FileNameJoin[{#, "Kernel", "PublicAPI.wl"}]] &, $Failed];
If[paRoot === $Failed, Print["PublicAPITests: package root not found"]; Abort[]];
Get[FileNameJoin[{paRoot, "Kernel", "PublicAPI.wl"}]];

ClearAll[t, subject, site, clinic, exposure, response];

gaussianData = Flatten[Table[
  With[{base = 1.5 + .35 g},
    Table[{N[k], "s" <> ToString[g], N[base + .7 k + .05 (-1)^k]}, {k, 0, 3}]],
  {g, 1, 4}], 1];

evaluationMonitorCount = 0; stepMonitorCount = 0;
gaussianFit = MixedEffectsModelFit[gaussianData, {1, t}, {{1}, subject},
  {t, subject}, Method -> "ML", OptimizationStarts -> 1, MaxIterations -> 160,
  ProgressReporting -> False,
  EvaluationMonitor :> (evaluationMonitorCount++),
  StepMonitor :> (stepMonitorCount++)];

VerificationTest[Head[gaussianFit], MixedEffectsModel,
  TestID -> "public-api-gaussian-object"]
VerificationTest[
  MatchQ[ToBoxes[gaussianFit, StandardForm], _InterpretationBox], True,
  TestID -> "public-api-wolfram-summary-box"]
VerificationTest[evaluationMonitorCount > 0 && stepMonitorCount > 0, True,
  TestID -> "public-api-standard-optimization-monitors"]
VerificationTest[
  AllTrue[{MixedEffectsModelFit, GeneralizedMixedEffectsModelFit,
      NonlinearMixedEffectsModelFit}, Function[head,
    MemberQ[First /@ Options[head], ProgressReporting] &&
      MemberQ[First /@ Options[head], EvaluationMonitor] &&
      MemberQ[First /@ Options[head], StepMonitor]]], True,
  TestID -> "public-api-progress-options-on-long-running-functions"]
VerificationTest[AssociationQ[gaussianFit["FixedEffects"]], True,
  TestID -> "public-api-fixed-effects-association"]
VerificationTest[AssociationQ[gaussianFit["RandomEffects"]], True,
  TestID -> "public-api-random-effects-association"]
VerificationTest[Head[gaussianFit["RandomEffectsDesignMatrix"]], SparseArray,
  TestID -> "public-api-sparse-random-design"]
VerificationTest[Keys[gaussianFit[{"AIC", "BIC", "Converged"}]],
  {"AIC", "BIC", "Converged"}, TestID -> "public-api-property-list-association"]
VerificationTest[Length[gaussianFit["ConditionalPredictedResponse"]], Length[gaussianData],
  TestID -> "public-api-fitted-length"]
VerificationTest[NumericQ[gaussianFit[1., "s1"]], True,
  TestID -> "public-api-positional-prediction"]
VerificationTest[NumericQ[gaussianFit[<|t -> 1., subject -> "s1"|>]], True,
  TestID -> "public-api-association-prediction"]
VerificationTest[
  gaussianFit[<|t -> 1., subject -> "new"|>, IncludeRandomEffects -> True,
    NewGroupAction -> "Population"],
  gaussianFit[<|t -> 1., subject -> "new"|>, IncludeRandomEffects -> False],
  SameTest -> (Abs[#1 - #2] < 10^-10 &), TestID -> "public-api-new-group-population"]

nestedData = Flatten[Table[
  {N[k], "site" <> ToString[s], "p" <> ToString[p],
    N[2. + .2 s + .1 p + .5 k]}, {s, 1, 2}, {p, 1, 2}, {k, 0, 2}], 2];
nestedFit = MixedEffectsModelFit[nestedData, {1, t},
  {{{1}, site}, {{1}, NestedGrouping[site, subject]}}, {t, site, subject},
  Method -> "ML", OptimizationStarts -> 1, MaxIterations -> 120];

VerificationTest[Length[nestedFit["GroupingVariables"]], 2,
  TestID -> "public-api-nested-two-structures"]
VerificationTest[AssociationQ[nestedFit["GroupLevels"]] &&
    Length[nestedFit["GroupLevels"]] == 2, True,
  TestID -> "public-api-nested-level-association"]

crossedData = Flatten[Table[{N[k], "s" <> ToString[s], "c" <> ToString[c],
    N[1. + .4 k + .15 s - .1 c]}, {s, 1, 3}, {c, 1, 2}, {k, 0, 1}], 2];
crossedFit = MixedEffectsModelFit[crossedData, {1, t},
  {{{1}, subject}, {{1}, clinic}}, {t, subject, clinic}, Method -> "ML",
  OptimizationStarts -> 1, MaxIterations -> 120];
VerificationTest[Dimensions[crossedFit["RandomEffectsDesignMatrix"]][[2]], 5,
  TestID -> "public-api-crossed-design-columns"]

missingData = ReplacePart[gaussianData, {3, 1} -> Missing["NA"]];
missingFit = MixedEffectsModelFit[missingData, {1, t}, {{1}, subject}, {t, subject},
  Method -> "ML", MissingDataMethod -> "Exclude", OptimizationStarts -> 1,
  MaxIterations -> 120];
VerificationTest[missingFit["ExcludedRowIndices"], {3},
  TestID -> "public-api-missing-row-audit"]

weightedOffsetFit = MixedEffectsModelFit[gaussianData, {1, t}, {{1}, subject},
  {t, subject}, Method -> "ML", Weights -> Table[1. + .1 i, {i, Length[gaussianData]}],
  LinearOffsetFunction -> (.05 t), OptimizationStarts -> 1, MaxIterations -> 120];
VerificationTest[Total[Abs[weightedOffsetFit["Offsets"]]] > 0., True,
  TestID -> "public-api-weights-offset"]

binomialData = Flatten[Table[
  With[{p = 1./(1. + Exp[-(-1. + .7 k + .15 g)])},
    {N[k], "g" <> ToString[g], Boole[Mod[k + g, 4] < Round[4 p]]}],
  {g, 1, 5}, {k, 0, 3}], 1];
binomialFit = GeneralizedMixedEffectsModelFit[binomialData, {1, t}, {{1}, subject},
  {t, subject}, ExponentialFamily -> "Binomial", LikelihoodApproximation -> "Laplace",
  OptimizationStarts -> 1, MaxIterations -> 120, InnerMaxIterations -> 80];
VerificationTest[binomialFit["Family"], "Binomial",
  TestID -> "public-api-binomial-family"]
VerificationTest[AllTrue[binomialFit["PredictedResponse"], 0. < # < 1. &], True,
  TestID -> "public-api-binomial-domain"]
VerificationTest[Length[binomialFit["MarginalPredictedResponse"]],
  Length[binomialData], TestID -> "public-api-marginal-prediction-row-count"]
VerificationTest[MemberQ[MixedEffectsFamily[], "NegativeBinomial2"], True,
  TestID -> "public-api-advanced-family-discovery"]
VerificationTest[
  MixedEffectsFamily[<|"Family" -> "NegativeBinomial2",
    "Parameters" -> <|"Size" -> 2.|>|>]["Family"],
  "NegativeBinomial2", TestID -> "public-api-advanced-family-constructor"]
VerificationTest[ZeroInflatedFamily["Poisson", .2]["Family"],
  "ZeroInflatedPoisson", TestID -> "public-api-zero-inflated-constructor"]
VerificationTest[FailureQ[HurdleFamily["Poisson", 1.2]], True,
  TestID -> "public-api-hurdle-probability-validation"]
VerificationTest[
  MatchQ[MixedEffectsFamily[<|"Family" -> "NegativeBinomial12",
      "Parameters" -> <|"LinearDispersion" -> .3,
        "QuadraticSize" -> Automatic|>|>],
    Failure["AutomaticAncillaryParameterNotSupported", _Association]], True,
  TestID -> "public-api-nb12-rejects-unestimated-secondary-automatic"]
VerificationTest[
  MatchQ[MixedEffectsFamily[<|"Family" -> "StudentT",
      "Parameters" -> <|"Scale" -> 1.,
        "DegreesOfFreedom" -> Automatic|>|>],
    Failure["AutomaticAncillaryParameterNotSupported", _Association]], True,
  TestID -> "public-api-student-t-rejects-unestimated-secondary-automatic"]

poissonData = Flatten[Table[
  {N[k], "g" <> ToString[g], N[1. + k], Round[Exp[-.4 + .25 k + .08 g] (1. + k)]},
  {g, 1, 4}, {k, 0, 3}], 1];
poissonFit = GeneralizedMixedEffectsModelFit[poissonData, {1, t}, {{1}, subject},
  {t, subject, exposure}, ExponentialFamily -> "Poisson",
  LinearOffsetFunction -> Log[exposure], OptimizationStarts -> 1,
  MaxIterations -> 120, InnerMaxIterations -> 80];
VerificationTest[poissonFit["Family"], "Poisson",
  TestID -> "public-api-poisson-offset-family"]
VerificationTest[Min[poissonFit["PredictedResponse"]] > 0., True,
  TestID -> "public-api-poisson-positive-mean"]

nb2Data = Flatten[Table[{N[k], "g" <> ToString[g],
    {0, 1, 1, 3, 0, 2, 4, 7}[[1 + Mod[2 g + k, 8]]]},
  {g, 1, 5}, {k, 0, 3}], 1];
nb2Fit = GeneralizedMixedEffectsModelFit[nb2Data, {1, t}, {{1}, subject},
  {t, subject}, ExponentialFamily -> <|"Family" -> "NegativeBinomial2",
    "Parameters" -> <|"Size" -> 2.|>|>, DispersionParameter -> 2.,
  OptimizationStarts -> 1, MaxIterations -> 180, InnerMaxIterations -> 80];
VerificationTest[{Head[nb2Fit], nb2Fit["Family"], nb2Fit["Converged"]},
  {MixedEffectsModel, "NegativeBinomial2", True},
  TestID -> "public-api-nb2-actual-fit"]

zeroInflatedData = Flatten[Table[{N[k], "g" <> ToString[g],
    {0, 0, 1, 0, 2, 0, 3, 1}[[1 + Mod[g + 2 k, 8]]]},
  {g, 1, 5}, {k, 0, 3}], 1];
zeroInflatedFit = GeneralizedMixedEffectsModelFit[zeroInflatedData, {1, t},
  {{1}, subject}, {t, subject},
  ExponentialFamily -> ZeroInflatedFamily["Poisson", .3],
  OptimizationStarts -> 1, MaxIterations -> 180, InnerMaxIterations -> 80];
VerificationTest[{Head[zeroInflatedFit], zeroInflatedFit["Family"],
    zeroInflatedFit["Converged"]},
  {MixedEffectsModel, "ZeroInflatedPoisson", True},
  TestID -> "public-api-zero-inflated-poisson-actual-fit"]
VerificationTest[Max[Abs[zeroInflatedFit["ConditionalPredictedResponse"] -
      .7 Exp[zeroInflatedFit["LinearPredictor"]]]] < 10.^-9, True,
  TestID -> "public-api-zero-inflated-conditional-response-mean"]
VerificationTest[Abs[zeroInflatedFit[<|t -> 0., subject -> "g1"|>] -
    First[zeroInflatedFit["ConditionalPredictedResponse"]]] < 10.^-9, True,
  TestID -> "public-api-zero-inflated-point-prediction-response-mean"]
VerificationTest[With[
    {fixedEta = zeroInflatedFit["DesignMatrix"].zeroInflatedFit["Beta"] +
        zeroInflatedFit["Offsets"],
     randomVariance = First@Diagonal[
       First@Values[zeroInflatedFit["RandomEffectCovarianceMatrices"]]]},
    Max[Abs[zeroInflatedFit["PopulationPredictedResponse"] -
        .7 Exp[fixedEta]]] < 10.^-9 &&
      Max[Abs[zeroInflatedFit["MarginalPredictedResponse"] -
        .7 Exp[fixedEta + randomVariance/2.]]] < 10.^-7], True,
  TestID -> "public-api-zero-inflated-population-and-marginal-response-mean"]
VerificationTest[
  Max[Abs[zeroInflatedFit["ConditionalResiduals"] -
      (zeroInflatedFit["Response"] -
        zeroInflatedFit["ConditionalPredictedResponse"])]] < 10.^-12 &&
    Max[Abs[zeroInflatedFit["MarginalResiduals"] -
      (zeroInflatedFit["Response"] -
        zeroInflatedFit["MarginalPredictedResponse"])]] < 10.^-12, True,
  TestID -> "public-api-zero-inflated-residual-response-scale"]

hurdleData = Flatten[Table[{N[k], "g" <> ToString[g],
    {0, 1, 2, 0, 3, 1, 4, 2}[[1 + Mod[3 g + k, 8]]]},
  {g, 1, 5}, {k, 0, 3}], 1];
hurdleFit = GeneralizedMixedEffectsModelFit[hurdleData, {1, t}, {{1}, subject},
  {t, subject}, ExponentialFamily -> HurdleFamily["Poisson", .25],
  OptimizationStarts -> 1, MaxIterations -> 180, InnerMaxIterations -> 80];
VerificationTest[{Head[hurdleFit], hurdleFit["Family"], hurdleFit["Converged"]},
  {MixedEffectsModel, "HurdlePoisson", True},
  TestID -> "public-api-hurdle-poisson-actual-fit"]
VerificationTest[With[{base = Exp[hurdleFit["LinearPredictor"]]},
    Max[Abs[hurdleFit["ConditionalPredictedResponse"] -
      .75 base/(1. - Exp[-base])]] < 10.^-9], True,
  TestID -> "public-api-hurdle-conditional-response-mean"]
VerificationTest[With[
    {base = Exp[hurdleFit["DesignMatrix"].hurdleFit["Beta"] +
        hurdleFit["Offsets"]]},
    Max[Abs[hurdleFit["PopulationPredictedResponse"] -
      .75 base/(1. - Exp[-base])]] < 10.^-9], True,
  TestID -> "public-api-hurdle-population-response-mean"]
VerificationTest[
  Max[Abs[hurdleFit["ConditionalResiduals"] -
      (hurdleFit["Response"] - hurdleFit["ConditionalPredictedResponse"])]] <
      10.^-12 &&
    And @@ (VectorQ[#, MMAMixedEffects`Private`paFiniteQ] & /@
      Values@hurdleFit[{"PearsonResiduals", "DevianceResiduals",
        "MarginalPredictedResponse"}]), True,
  TestID -> "public-api-hurdle-all-residuals-and-marginal-mean"]

continuousData = Flatten[Table[
  {N[k], "g" <> ToString[g], N[Exp[.3 + .18 k + .04 g] (1. + .02 (-1)^k)]},
  {g, 1, 4}, {k, 0, 2}], 1];
gammaFit = GeneralizedMixedEffectsModelFit[continuousData, {1, t}, {{1}, subject},
  {t, subject}, ExponentialFamily -> "Gamma", LinkFunction -> "Log",
  DispersionParameter -> .15, OptimizationStarts -> 1, MaxIterations -> 100,
  InnerMaxIterations -> 60];
VerificationTest[gammaFit["Family"], "Gamma",
  TestID -> "public-api-gamma-family"]

inverseGaussianFit = GeneralizedMixedEffectsModelFit[continuousData, {1, t},
  {{1}, subject}, {t, subject}, ExponentialFamily -> "InverseGaussian",
  LinkFunction -> "Log", DispersionParameter -> .1, OptimizationStarts -> 1,
  MaxIterations -> 100, InnerMaxIterations -> 60];
VerificationTest[inverseGaussianFit["Family"], "InverseGaussian",
  TestID -> "public-api-inverse-gaussian-family"]

generalizedGaussianFit = GeneralizedMixedEffectsModelFit[gaussianData, {1, t},
  {{1}, subject}, {t, subject}, ExponentialFamily -> "Gaussian",
  OptimizationStarts -> 1, MaxIterations -> 100, InnerMaxIterations -> 60];
VerificationTest[generalizedGaussianFit["Family"], "Gaussian",
  TestID -> "public-api-generalized-gaussian-family"]

VerificationTest[
  Quiet[MixedEffectsModelFit[gaussianData, {1, t}, {{1}, subject}, {t, subject},
    "NotAnOption" -> 1]], $Failed, TestID -> "public-api-rejects-unknown-option"]
VerificationTest[MemberQ[gaussianFit["Properties"], "ConvergenceReport"], True,
  TestID -> "public-api-properties-complete"]
VerificationTest[BooleanQ[gaussianFit["Converged"]] &&
    AssociationQ[gaussianFit["ConvergenceReport"]], True,
  TestID -> "public-api-convergence-is-diagnostic"]
VerificationTest[
  ListQ[gaussianFit["ConvergenceReport"]["Gradient"]] &&
    BooleanQ[gaussianFit["ConvergenceReport"]["GradientReliable"]] &&
    (VectorQ[gaussianFit["ConvergenceReport"]["Gradient"], NumericQ] ||
      !TrueQ[gaussianFit["ConvergenceReport"]["GradientReliable"]]), True,
  TestID -> "public-api-adaptive-gradient-audit"]
