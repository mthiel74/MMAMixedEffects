releaseRoot = DirectoryName[$InputFileName];
pacletParent = FileNameJoin[{releaseRoot, "PacletFinal"}];
pacletRoot = FileNameJoin[{pacletParent, "MMAMixedEffects"}];
expectedVersion = Lookup[First[Get[FileNameJoin[{DirectoryName[releaseRoot],
  "PacletInfo.wl"}]]], "Version"];

loaded = PacletDirectoryLoad[pacletParent];
Needs["MMAMixedEffects`"];

ClearAll[t, subject, asym, rate];

gaussianData = Flatten[Table[
   {N[k], "s" <> ToString[g],
    N[1.2 + .35 g + .65 k + .04 (-1)^(g + k)]},
   {g, 1, 4}, {k, 0, 3}], 1];

gaussianFit = MixedEffectsModelFit[
   gaussianData, {1, t}, {{1}, subject}, {t, subject},
   Method -> "ML", OptimizationStarts -> 1, MaxIterations -> 160,
   ProgressReporting -> False];

binomialData = Flatten[Table[
   With[{eta = -1.1 + .55 k + .12 g},
    {N[k], "g" <> ToString[g],
     Boole[Mod[3 k + g, 7] < Round[7./(1. + Exp[-eta])]]}],
   {g, 1, 6}, {k, 0, 4}], 1];

generalizedFit = GeneralizedMixedEffectsModelFit[
   binomialData, {1, t}, {{1}, subject}, {t, subject},
   ExponentialFamily -> "Binomial", LikelihoodApproximation -> "Laplace",
   OptimizationStarts -> 1, MaxIterations -> 120,
   InnerMaxIterations -> 80, ProgressReporting -> False];

nonlinearData = Flatten[Table[
   {N[x], "n" <> ToString[g],
    N[(82. + 2. g) (1. - Exp[-(.38 + .01 g) x]) + .03 Cos[x + g]]},
   {g, 1, 4}, {x, {1., 2., 3., 5., 7.}}], 1];

nonlinearFit = NonlinearMixedEffectsModelFit[
   nonlinearData, asym (1. - Exp[-rate t]),
   {asym -> 85., rate -> .4}, {{asym}, subject}, {t, subject},
   Method -> "ML", OptimizationStarts -> 1, MaxIterations -> 140,
   InnerMaxIterations -> 90, ProgressReporting -> False];

checks = <|
   "PacletDirectoryLoaded" ->
     MatchQ[loaded, {_String ..}] &&
      MemberQ[ExpandFileName /@ loaded, ExpandFileName[pacletParent]],
   "PacletVersion" -> Quiet@Check[
      First@Cases[PacletFind["MMAMixedEffects"],
        p_PacletObject /; p["Location"] === pacletRoot :> p["Version"]],
      Missing["NotFound"]],
   "ContextMappedLoaderFile" ->
     FileExistsQ[FileNameJoin[{pacletRoot, "Kernel", "MMAMixedEffects.wl"}]],
   "PublicSymbols" -> And @@ (NameQ /@ {
       "MMAMixedEffects`MixedEffectsModelFit",
       "MMAMixedEffects`GeneralizedMixedEffectsModelFit",
       "MMAMixedEffects`NonlinearMixedEffectsModelFit",
       "MMAMixedEffects`MixedEffectsModel",
       "MMAMixedEffects`MixedEffectsFamily",
       "MMAMixedEffects`NestedGrouping"}),
   "GaussianObject" -> MatchQ[gaussianFit, _MixedEffectsModel],
   "GaussianPrediction" -> NumericQ[gaussianFit[1., "s1"]],
   "GeneralizedObject" -> MatchQ[generalizedFit, _MixedEffectsModel],
   "GeneralizedPrediction" ->
     MatchQ[generalizedFit[1., "g1"], _?NumericQ] &&
      0. < generalizedFit[1., "g1"] < 1.,
   "NonlinearObject" -> MatchQ[nonlinearFit, _MixedEffectsModel],
   "NonlinearPrediction" -> NumericQ[nonlinearFit[3., "n1"]],
   "AllDiagnosticsPresent" -> And @@
     (AssociationQ[#1["ConvergenceReport"]] &&
         BooleanQ[#1["Converged"]] && ListQ[#1["Warnings"]] & /@
       {gaussianFit, generalizedFit, nonlinearFit})
   |>;

Print[checks];
Export[FileNameJoin[{releaseRoot, "built-paclet-smoke.log"}],
  ToString[InputForm[checks]] <> "\n" <>
   If[checks["PacletVersion"] === expectedVersion &&
     And @@ Values@KeyDrop[checks, "PacletVersion"],
    "BUILT PACLET SMOKE: PASS\n", "BUILT PACLET SMOKE: FAIL\n"], "Text"];
If[checks["PacletVersion"] === expectedVersion &&
   And @@ Values@KeyDrop[checks, "PacletVersion"],
  Print["BUILT PACLET SMOKE: PASS"];
  Exit[0],
  Print["BUILT PACLET SMOKE: FAIL"];
  Exit[1]];
