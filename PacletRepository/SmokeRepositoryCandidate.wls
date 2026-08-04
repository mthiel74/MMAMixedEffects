(* Smoke the publisher-qualified source copy before repository preview. *)

If[Length[$ScriptCommandLine] < 2,
  Print["Usage: wolframscript -file SmokeRepositoryCandidate.wls /path/to/MarcoThiel/MMAMixedEffects"];
  Exit[2]
];

root = ExpandFileName[Last[$ScriptCommandLine]];
info = Quiet[Check[Get[FileNameJoin[{root, "PacletInfo.wl"}]], $Failed]];
load = Quiet[Check[Get[FileNameJoin[{root, "Kernel", "init.m"}]]; True, False]];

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

checks = <|"Name" -> nameOK, "Context" -> contextOK,
  "GaussianFit" -> gaussianOK|>;
Print[checks];
If[And @@ Values[checks], Print["REPOSITORY CANDIDATE SMOKE: PASS"]; Exit[0],
  Print["REPOSITORY CANDIDATE SMOKE: FAIL"]; Exit[1]];
