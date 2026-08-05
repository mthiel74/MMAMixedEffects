(* Smoke the publisher-qualified source copy before repository preview. *)

If[Length[$ScriptCommandLine] < 2,
  Print["Usage: wolframscript -file SmokeRepositoryCandidate.wls /path/to/MarcoThiel/MMAMixedEffects"];
  Exit[2]
];

root = ExpandFileName[Last[$ScriptCommandLine]];
info = Quiet[Check[Get[FileNameJoin[{root, "PacletInfo.wl"}]], $Failed]];
(* Load exactly as an installing user does: through the PacletManager context
   resolution, not Get[init.m], so a missing context-mapped kernel file fails
   this gate. *)
load = Quiet[Check[
  PacletDirectoryLoad[root];
  Needs["MarcoThiel`MMAMixedEffects`"]; True, False]];

nameOK = info =!= $Failed && !FreeQ[info, "MarcoThiel/MMAMixedEffects"];
contextOK = load && Length[Names["MarcoThiel`MMAMixedEffects`*"]] >= 6;

data = Flatten[Table[Table[{N[t], "G" <> ToString[g],
    2. + .4 t + .7 Sin[g] + .08 Cos[t + g]}, {t, 0, 3}], {g, 1, 6}], 1];
fit = Quiet[Check[
  MarcoThiel`MMAMixedEffects`MixedEffectsModelFit[
    data, {1, x}, {{1}, group}, {x, group}, Method -> "REML"], $Failed]];
gaussianOK = fit =!= $Failed && TrueQ[fit["Converged"]] &&
  AssociationQ[fit["FixedEffects"]] &&
  VectorQ[Values[fit["FixedEffects"]], NumericQ];
If[!gaussianOK,
  Print["Gaussian diagnostic fit: ", InputForm[fit]];
  If[fit =!= $Failed,
    Print["Gaussian diagnostic properties: ",
      InputForm[Quiet[fit[{"FixedEffects", "Converged", "Warnings",
        "ConvergenceReport"}]]]]]];

binomialData = Flatten[Table[
  With[{eta = -1.1 + .55 k + .12 g},
    {N[k], "g" <> ToString[g],
      Boole[Mod[3 k + g, 7] < Round[7./(1. + Exp[-eta])]]}],
  {g, 1, 6}, {k, 0, 4}], 1];
generalizedFit = Quiet[Check[
  MarcoThiel`MMAMixedEffects`GeneralizedMixedEffectsModelFit[
    binomialData, {1, t}, {{1}, subject}, {t, subject},
    ExponentialFamily -> "Binomial", LikelihoodApproximation -> "Laplace",
    OptimizationStarts -> 1, MaxIterations -> 120,
    InnerMaxIterations -> 80, ProgressReporting -> False], $Failed]];
generalizedOK = generalizedFit =!= $Failed &&
  MatchQ[generalizedFit, _MarcoThiel`MMAMixedEffects`MixedEffectsModel] &&
  NumericQ[generalizedFit[1., "g1"]] &&
  0. < generalizedFit[1., "g1"] < 1.;

nonlinearData = Flatten[Table[
  {N[x], "n" <> ToString[g],
    N[(82. + 2. g)*(1. - Exp[-(.38 + .01 g)*x]) + .03 Cos[x + g]]},
  {g, 1, 4}, {x, {1., 2., 3., 5., 7.}}], 1];
nonlinearFit = Quiet[Check[
  MarcoThiel`MMAMixedEffects`NonlinearMixedEffectsModelFit[
    nonlinearData, asym*(1. - Exp[-rate*t]),
    {asym -> 85., rate -> .4}, {{asym}, subject}, {t, subject},
    Method -> "ML", OptimizationStarts -> 1, MaxIterations -> 140,
    InnerMaxIterations -> 90, ProgressReporting -> False], $Failed]];
nonlinearOK = nonlinearFit =!= $Failed &&
  MatchQ[nonlinearFit, _MarcoThiel`MMAMixedEffects`MixedEffectsModel] &&
  NumericQ[nonlinearFit[3., "n1"]];

checks = <|"Name" -> nameOK, "Context" -> contextOK,
  "GaussianFit" -> gaussianOK, "GeneralizedFit" -> generalizedOK,
  "NonlinearFit" -> nonlinearOK|>;
Print[checks];
If[And @@ Values[checks], Print["REPOSITORY CANDIDATE SMOKE: PASS"]; Exit[0],
  Print["REPOSITORY CANDIDATE SMOKE: FAIL"]; Exit[1]];
